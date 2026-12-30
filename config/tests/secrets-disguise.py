"""Checks nixos/secrets/disguise.py: a value is found wherever an answer is cut, and what waits for the next chunk doesn't tell how the value begins."""

import json
from urllib.parse import quote

from disguise import DECODERS, Disguise, fake_of

value = "ghp_Ab3dE/gH+jKlM&nOpQ'rSt<Uv9"
disguise = Disguise([(value, fake_of(value))])


def sent(*chunks):
    feed = disguise.stream(DECODERS["identity"]())
    return [b"".join(feed(chunk)) for chunk in [*chunks, b""]]


text = f"x {value} y{quote(value, safe='')}\n{json.dumps(value)} é".encode()
whole = disguise.whole(text)
assert value.encode() not in whole and len(whole) == len(text)
for first in range(1, len(text)):
    for second in range(first + 1, len(text)):
        assert b"".join(sent(text[:first], text[first:second], text[second:])) == whole, (first, second)

for length in range(1, len(value)):
    right, wrong = value[:length], value[: length - 1] + "~"
    assert [len(chunk) for chunk in sent(right.encode())] == [len(chunk) for chunk in sent(wrong.encode())], length
