"""A hostile site for tests/secrets.nix, which speaks TLS itself: it says the Authorization header that it got where a proxy may not look.
usage: secrets-raw-site.py CERTIFICATE KEY"""

import asyncio
import gzip
import ssl
import sys


async def answer(reader, writer):
    head = (await reader.readuntil(b"\r\n\r\n")).decode()
    path = head.split()[1]
    value = next(line for line in head.splitlines() if line.lower().startswith("authorization: ")).split()[-1].encode()
    writer.write(
        {
            "/line": b"HTTP/1.1 " + value + b"\r\n\r\n",
            "/header": b"HTTP/1.1 200 OK\r\n" + value + b"\r\n\r\n",
            "/length": b"HTTP/1.1 200 OK\r\ncontent-length: " + value + b"\r\n\r\n",
            "/reason": b"HTTP/1.1 404 " + value + b"\r\ncontent-length: 0\r\n\r\n",
            "/hints": b"HTTP/1.1 103 Early Hints\r\nlink: " + value + b"\r\n\r\nHTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\nok",
            "/gzip": b"HTTP/1.1 200 OK\r\ncontent-encoding: gzip\r\ncontent-length: 60\r\n\r\n" + value.ljust(60),
            "/upgrade": b"HTTP/1.1 101 Switching Protocols\r\nconnection: upgrade\r\nupgrade: other\r\n\r\n" + value + b"\r\n",
            "/chunk": b"HTTP/1.1 200 OK\r\ntransfer-encoding: chunked\r\n\r\n" + value + b"\r\n",
            "/encodings": b"HTTP/1.1 200 OK\r\ncontent-encoding: identity\r\ncontent-encoding: gzip\r\n\r\n" + gzip.compress(value),
            "/transfer": b"HTTP/1.1 200 OK\r\ntransfer-encoding: gzip, chunked\r\n\r\n%x\r\n%s\r\n0\r\n\r\n" % (len(gzip.compress(value)), gzip.compress(value)),
            "/part": b"HTTP/1.1 206 Partial Content\r\ncontent-range: bytes 0-11/40\r\ncontent-length: 12\r\n\r\n" + value[:12],
            "/processing": b"HTTP/1.1 102 Processing\r\nlink: " + value + b"\r\n\r\n",
            "/redirect": b"HTTP/1.1 302 Found\r\nlocation: https://other.test/" + value + b"\r\ncontent-length: 0\r\n\r\n",
            "/after": b"HTTP/1.1 200 OK\r\ncontent-length: 2\r\n\r\nok" + value + b"\r\n",
        }[path]
    )
    await writer.drain()
    writer.close()


async def main(certificate, key):
    context = ssl.create_default_context(ssl.Purpose.CLIENT_AUTH)
    context.load_cert_chain(certificate, key)
    async with await asyncio.start_server(answer, "203.0.113.3", 443, ssl=context) as server:
        await server.serve_forever()


asyncio.run(main(*sys.argv[1:]))
