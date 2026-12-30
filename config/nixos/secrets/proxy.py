"""The proxy that puts the real secrets in the place of agents' fakes: mitmproxy's core, with an addon. It goes out through squid alone, which refuses the loopback and local networks.
usage: proxy.py PORT SQUID STATE RUNTIME CERTIFICATES"""

import asyncio
import json
import logging
import os
import pwd
import socket
import sys
from dataclasses import asdict, replace
from pathlib import Path
from urllib.parse import urlsplit

from disguise import CONTENT_TYPES, DECODERS, Disguise, Field, Header, Refused, Secret, in_body, in_header, new_secret
from mitmproxy import connection, http, master, options
from mitmproxy.addons import core, disable_h2c, next_layer, proxyserver, tlsconfig
from mitmproxy.proxy.layers import TCPLayer
from mitmproxy.proxy.layers.http import _http1
from mitmproxy.proxy.layers.websocket import WebsocketConnection
from wsproto import events


class Store:
    """The secrets by name, and their file."""

    def __init__(self, path):
        self.path = path
        self.secrets = {name: Secret(**fields) for name, fields in json.loads(path.read_text()).items()} if path.exists() else {}

    def change(self, secrets):
        new = self.path.with_suffix(".new")
        with open(new, "w") as file:
            json.dump({name: asdict(secret) for name, secret in secrets.items()}, file)
            file.flush()
            os.fsync(file.fileno())
        new.replace(self.path)
        self.secrets = secrets

    def of(self, user):
        return [secret for secret in self.secrets.values() if user in secret.fakes]

    def answer(self, asked):
        """Does what the operator asks, and gives what may be known of the secrets: never a value."""
        match asked:
            case {"add": {"name": str(name), "value": str(value), "sites": sites, "places": places, "users": users}}:
                if not (name.isascii() and name.isidentifier()):
                    raise Refused("a name is one of an environment variable")
                for user in users:
                    try:
                        pwd.getpwnam(user)
                    except KeyError:
                        raise Refused("there is no such user") from None
                self.change({**self.secrets, name: new_secret(value, sites, places, users)})
            case {"remove": str(name)}:
                if name not in self.secrets:
                    raise Refused("there is no such secret")
                self.change({other: secret for other, secret in self.secrets.items() if other != name})
            case {"list": _}:
                pass
            case _:
                raise Refused("add, remove or list")
        return [
            {"name": name, "sites": secret.sites, "places": secret.places, "users": list(secret.fakes)}
            for name, secret in self.secrets.items()
        ]


def user_of(client):
    """The user whose socket is at the other end of a connection on the loopback, as the kernel says."""

    def hexadecimal(address):
        return f"{int.from_bytes(socket.inet_aton(address[0]), sys.byteorder):08X}:{address[1]:04X}"

    ends = [hexadecimal(client.peername), hexadecimal(client.sockname)]
    for line in Path("/proc/net/tcp").read_text().splitlines()[1:]:
        fields = line.split()
        # a socket that its process has closed has inode 0, and says that it is root's
        if fields[1:3] == ends and fields[9] != "0":
            try:
                return pwd.getpwuid(int(fields[7])).pw_name
            except KeyError:
                return None
    return None


class Substitution:
    def __init__(self, store, own_address):
        self.store = store
        self.own_address = own_address
        self.users = {}

    def client_connected(self, client):
        self.users[client.id] = user_of(client)

    def client_disconnected(self, client):
        self.users.pop(client.id, None)

    def secrets_at(self, client, address):
        user = self.users.get(client.id)
        return [(secret, secret.fakes[user]) for secret in self.store.of(user) if address[1] == 443 and address[0] in secret.sites]

    def disguise(self, client):
        user = self.users.get(client.id)
        return Disguise([(secret.value, secret.fakes[user]) for secret in self.store.of(user)])

    # What is no site of the agent's secrets is a tunnel. So is a connection that names another site than the one it goes to.
    def next_layer(self, data):
        address = data.context.server.address
        if address and not self.secrets_at(data.context.client, address):
            data.layer = TCPLayer(data.context, ignore=True)

    def tls_clienthello(self, data):
        data.ignore_connection = data.client_hello.sni != data.context.server.address[0]

    def requestheaders(self, flow):
        request = flow.request
        if (request.host, request.port) == self.own_address and not flow.client_conn.tls_established:
            user = self.users.get(flow.client_conn.id)
            known = [
                {"name": name, "sites": secret.sites, "places": secret.places, "fake": secret.fakes[user]}
                for name, secret in self.store.secrets.items()
                if user in secret.fakes
            ]
            flow.response = http.Response.make(200, json.dumps(known), {"content-type": "application/json"})
            return
        if not flow.client_conn.tls_established:
            request.stream = True
            return
        named = request.headers.get_all("host") + ([request.authority] if request.authority else [])
        if request.method == "CONNECT" or any(name.lower().removesuffix(":443") != request.host for name in named):
            flow.response = http.Response.make(421, "This connection is for another host.\n")
            return
        if "accept-encoding" in request.headers:
            request.headers["accept-encoding"] = "gzip, br"
        flow.metadata["places"] = []
        # A page of another site that has learnt a fake may not spend it from the agent's browser, which says whose the page is.
        origins = [urlsplit(origin) for origin in request.headers.get_all("origin")]
        content_type = request.headers.get("content-type", "").partition(";")[0].strip().lower()
        for secret, fake in self.secrets_at(flow.client_conn, (request.host, request.port)):
            if any(origin.scheme != "https" or origin.netloc not in secret.sites for origin in origins):
                continue
            names = {place.name.encode() for place in secret.substitutes_in(Header)}
            before = request.headers.fields
            request.headers.fields = tuple(
                (name, in_header(value, fake.encode(), secret.value.encode()) if name.lower() in names else value)
                for name, value in before
            )
            places = [
                (place, fake, secret.value)
                for place in secret.substitutes_in(Field)
                if place.path == request.path and CONTENT_TYPES[place.kind] == content_type
            ]
            flow.metadata["places"] += places
            if places or request.headers.fields != before:
                # an answer in pieces could have a value in two of them
                request.headers.pop("range", None)
        request.stream = not flow.metadata["places"]

    def request(self, flow):
        for place, fake, real in flow.metadata.get("places", []):
            if flow.request.raw_content and "content-encoding" not in flow.request.headers:
                flow.request.content = in_body(place, flow.request.raw_content, fake, real)

    def responseheaders(self, flow):
        response = flow.response
        response.stream = True
        if not flow.client_conn.tls_established:
            return
        disguise = self.disguise(flow.client_conn)
        response.headers.fields = tuple((disguise.whole(name), disguise.whole(value)) for name, value in response.headers.fields)
        response.data.reason = disguise.whole(response.data.reason)
        encoding = response.headers.get("content-encoding", "identity").strip().lower()
        if encoding not in DECODERS or "content-range" in response.headers and "range" not in flow.request.headers:
            flow.kill()
            return
        if encoding != "identity":
            response.headers.pop("content-encoding")
            response.headers.pop("content-length", None)
            if response.is_http11 and flow.request.is_http11 and flow.request.method != "HEAD" and response.status_code not in (204, 304):
                response.headers["transfer-encoding"] = "chunked"
        response.stream = disguise.stream(DECODERS[encoding]())

    def response(self, flow):
        if flow.response.status_code == 101 and not flow.websocket:
            flow.kill()
        if flow.response.trailers and flow.client_conn.tls_established:
            disguise = self.disguise(flow.client_conn)
            flow.response.trailers.fields = tuple((name, disguise.whole(value)) for name, value in flow.response.trailers.fields)

    def websocket_message(self, flow):
        messages = flow.websocket.messages
        if flow.client_conn.tls_established and not messages[-1].from_client:
            messages[-1].content = self.disguise(flow.client_conn).whole(messages[-1].content)
        # mitmproxy keeps them all
        del messages[:-1]


def disguise_control_frames(substitution):
    """mitmproxy has no hook for what a websocket's pings, pongs and end say."""
    send = WebsocketConnection.send2

    def send2(self, event):
        if isinstance(self.conn, connection.Client) and self.conn.tls_established:
            whole = substitution.disguise(self.conn).whole
            match event:
                case events.Ping() | events.Pong():
                    event = replace(event, payload=whole(bytes(event.payload)))
                case events.CloseConnection(reason=str(reason)):
                    event = replace(event, reason=whole(reason.encode()).decode())
        return send(self, event)

    WebsocketConnection.send2 = send2


class Failures(logging.Handler):
    """Says where something failed, and nothing else: mitmproxy's messages have pieces of requests and answers in them."""

    def emit(self, record):
        if record.exc_info and record.exc_info[1]:
            trace = record.exc_info[2]
            while trace and trace.tb_next:
                trace = trace.tb_next
            where = f"{trace.tb_frame.f_code.co_filename}:{trace.tb_lineno}" if trace else "?"
            print(f"{record.exc_info[0].__name__} at {where}", file=sys.stderr, flush=True)


async def serve_operator(store, reader, writer):
    """One line of JSON in, one out. Whoever may open the socket may ask, which its mode decides."""
    try:
        answer = {"secrets": store.answer(json.loads(await reader.readline()))}
    except Refused as refused:
        answer = {"refused": str(refused)}
    except Exception:
        answer = {"refused": "it can't be read"}
    writer.write(json.dumps(answer).encode() + b"\n")
    await writer.drain()
    writer.close()


def publish(path, text):
    path.write_text(text)
    path.chmod(0o644)


async def main(port, squid, state, runtime, certificates):
    logging.getLogger().handlers = [Failures()]
    # What a site sends that can't be parsed is quoted in this page.
    page = _http1.format_error
    _http1.format_error = lambda status, _: page(status, "The secrets proxy has no answer of this site that it can read, or the site's certificate is not good.")
    store = Store(state / "secrets.json")
    substitution = Substitution(store, ("127.0.0.1", int(port)))
    disguise_control_frames(substitution)
    proxy = master.Master(options.Options())
    proxy.addons.add(
        core.Core(), proxyserver.Proxyserver(), disable_h2c.DisableH2C(),
        substitution, next_layer.NextLayer(), tlsconfig.TlsConfig(),
    )  # fmt: skip
    proxy.options.update(
        mode=[f"upstream:http://{squid}"],
        listen_host="127.0.0.1",
        listen_port=int(port),
        confdir=str(state / "authority"),
        ssl_verify_upstream_trusted_ca=certificates,
        # In HTTP/2 mitmproxy takes in all of a body at once, however slowly the site reads it.
        http2=False,
        tcp_timeout=24 * 60 * 60,
    )
    authority = (state / "authority/mitmproxy-ca-cert.pem").read_text()
    publish(runtime / "authority.pem", authority)
    publish(runtime / "certificates.pem", Path(certificates).read_text() + "\n" + authority)
    operator = await asyncio.start_unix_server(lambda reader, writer: serve_operator(store, reader, writer), runtime / "operator.sock")
    async with operator:
        running = asyncio.create_task(proxy.run())
        while not proxy.addons.get("proxyserver").listen_addrs():
            if running.done():
                sys.exit("it can't listen")
            await asyncio.sleep(0.05)
        if notify := os.environ.get("NOTIFY_SOCKET"):
            socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM).sendto(b"READY=1", notify)
        await running


if __name__ == "__main__":
    port, squid, state, runtime, certificates = sys.argv[1:]
    asyncio.run(main(port, squid, Path(state), Path(runtime), certificates))
