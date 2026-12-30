"""What a secret is, where its real value may stand in a request, and how a real value in an answer becomes the fake again. Nothing here does IO."""

import base64
import html
import json
import re
import secrets
import string
import zlib
from dataclasses import dataclass
from urllib.parse import parse_qsl, quote, quote_plus

import brotli


class Refused(Exception):
    """Why something isn't done. It never has a value in it."""


@dataclass(frozen=True)
class Header:
    name: str


@dataclass(frozen=True)
class Field:
    """A field of the body that is sent to the path. In JSON, dots lead to a field of a field."""

    kind: str
    path: str
    field: str


CONTENT_TYPES = {"form": "application/x-www-form-urlencoded", "json": "application/json"}


def parse_place(text):
    match text.split():
        case ["header", name]:
            return Header(name.lower())
        case [("form" | "json") as kind, path, field] if path.startswith("/") and "?" not in path:
            return Field(kind, path, field)
    raise Refused("a place is `header NAME`, `form /PATH FIELD` or `json /PATH FIELD`")


@dataclass(frozen=True)
class Secret:
    value: str
    sites: tuple
    places: tuple  # as they are written, which parse_place reads
    fakes: dict  # by user

    def substitutes_in(self, kind):
        return [place for place in map(parse_place, self.places) if isinstance(place, kind)]


def new_secret(value, sites, places, users):
    # An answer changes when a guess in it is right, so what can be guessed can be found out.
    if len(value) < 12:
        raise Refused("a value has at least 12 characters: a shorter one can be guessed through the proxy")
    if not re.fullmatch(r"[!-~]+", value):
        raise Refused("a value is printable ASCII without spaces")
    if not sites or not places or not users:
        raise Refused("a secret has a site, a place and a user")
    for site in sites:
        if not re.fullmatch(r"([a-z0-9]([a-z0-9-]*[a-z0-9])?\.)+[a-z][a-z0-9-]*", site):
            raise Refused("a site is an exact host name, in small letters")
    for place in places:
        parse_place(place)
    return Secret(value, tuple(sites), tuple(places), {user: fake_of(value) for user in users})


KNOWN_PREFIX = re.compile(r"gh[opsur]_|github_pat_|glpat-|sk-ant-|sk-|xox[bp]-|npm_|hf_|")


def fake_of(value):
    """Random, with each letter a letter and each digit a digit, so that it is as long as the value in every encoding of `written`."""
    kinds = [string.ascii_lowercase, string.ascii_uppercase, string.digits]
    prefix = KNOWN_PREFIX.match(value).group()
    rest = value[len(prefix) :]
    if sum(character.isalnum() for character in rest) < 8:
        raise Refused("a value has at least 8 letters and digits")
    while True:
        fake = prefix + "".join(secrets.choice(next((kind for kind in kinds if c in kind), c)) for c in rest)
        if fake != value:
            return fake


def in_header(text, fake, real):
    """The header's value (bytes) with the real one for the fake, also within Basic's base64."""
    scheme, _, credentials = text.partition(b" ")
    if scheme.lower() == b"basic":
        try:
            plain = base64.b64decode(credentials.strip(), validate=True)
        except ValueError:
            return text
        return scheme + b" " + base64.b64encode(plain.replace(fake, real)) if fake in plain else text
    return text.replace(fake, real)


def in_body(place, body, fake, real):
    """The body with the real value where the place's field is the fake and nothing else."""
    if place.kind == "form":
        return b"&".join(
            pair.partition(b"=")[0] + b"=" + quote_plus(real).encode()
            if parse_qsl(pair.decode("latin1"), keep_blank_values=True) == [(place.field, fake)]
            else pair
            for pair in body.split(b"&")
        )
    try:
        document = json.loads(body)
    except (ValueError, RecursionError):
        return body
    *parents, last = place.field.split(".")
    inner = document
    for name in parents:
        inner = inner.get(name) if isinstance(inner, dict) else None
    if not isinstance(inner, dict) or inner.get(last) != fake:
        return body
    inner[last] = real
    return json.dumps(document).encode()


def written(value):
    """The ways a site may write the value, in an order that is the same for every value. Of base64 there are three, by where in it the value begins, each without the characters that its neighbours have a part in."""
    plain = value.encode()
    encoded = [
        base64.b64encode(bytes(before) + plain)[start : (before + len(plain)) * 8 // 6]
        for before, start in [(0, 0), (1, 2), (2, 3)]
    ]
    forms = [plain, *encoded, *(form.replace(b"+", b"-").replace(b"/", b"_") for form in encoded)]
    percent = [quote(form, safe="").encode() for form in forms]
    lower = [re.sub(rb"%..", lambda found: found.group().lower(), form) for form in percent]
    in_json = json.dumps(value)[1:-1].encode()
    in_script = re.sub(rb"[<>&']", lambda found: b"\\u%04x" % ord(found.group()), in_json)
    return [
        *forms, *percent, *lower,
        in_json, in_json.replace(b"/", b"\\/"), in_script, in_script.replace(b"/", b"\\/"),
        html.escape(value).encode(), html.escape(value, quote=False).encode(), html.escape(value).replace("&#x27;", "&#39;").encode(),
    ]  # fmt: skip


class Disguise:
    """Makes real values their fakes, given the pairs of both. What it gives is as long as what it was given."""

    def __init__(self, pairs):
        self.forms = {
            real: fake if len(fake) == len(real) else b"*" * len(real)
            for value, stand_in in pairs
            for real, fake in zip(written(value), written(stand_in))
        }
        self.longest = max(map(len, self.forms), default=1)

    def whole(self, data):
        for real, fake in self.forms.items():
            data = data.replace(real, fake)
        return data

    def stream(self, decode):
        """A function from each chunk, and b"" at the end, to the chunks to send on. The end of a chunk waits for the next if it has no space in it, whether or not a value begins so: if only a value's beginning waited, a site that echoes would tell who watches the clock how the value begins."""
        held = b""

        def feed(chunk):
            nonlocal held
            text = self.whole(held + decode(chunk))
            tail = text[len(text) - min(len(text), self.longest - 1) :] if chunk else b""
            keep = len(tail) - 1 - max(tail.rfind(space) for space in b" \t\r\n")
            text, held = text[: len(text) - keep], text[len(text) - keep :]
            return [text] if text else []

        return feed


def gunzip():
    """gzip's decoder: a body may be several streams, one after another."""
    current = zlib.decompressobj(31)

    def decode(chunk):
        nonlocal current
        plain = b""
        while chunk:
            plain += current.decompress(chunk)
            chunk = current.unused_data
            if current.eof:
                current = zlib.decompressobj(31)
        return plain

    return decode


def unbrotli():
    decoder = brotli.Decompressor()
    return lambda chunk: decoder.process(chunk) if chunk else b""


# What an answer may be compressed with, which is all that sites are asked for.
DECODERS = {"identity": lambda: lambda chunk: chunk, "gzip": gunzip, "br": unbrotli}
