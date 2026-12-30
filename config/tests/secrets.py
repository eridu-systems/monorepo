# The script of secrets.nix.
import json
import shlex

REAL = "ghp_Rea1Va1ueRea1Va1ueRea1Va1ueRea1Va1ue"
PASSWORD = "c0rrect/horse+battery&stap1e"


def run(user, command):
    return machine.execute(f"runuser -u {user} -- bash -c {shlex.quote('. /etc/agent-environment; cd /tmp; export HOME=/data/' + user + '; ' + command)} 2>&1")


def succeed(user, command):
    status, output = run(user, command)
    assert status == 0, (command, output)
    # whatever an agent does, it sees no real value
    assert REAL not in output and PASSWORD not in output, (command, output)
    return output


def received():
    lines = [json.loads(line) for line in machine.succeed("cat /tmp/received").splitlines()]
    machine.succeed("rm /tmp/received")
    return lines


def add(name, value, arguments):
    return machine.succeed(f"printf %s {shlex.quote(value)} | secret add {name} {arguments}")


def fakes(user):
    return {secret["name"]: secret["fake"] for secret in json.loads(succeed(user, "curl -sS $SECRETS"))}


machine.wait_for_unit("multi-user.target")
machine.wait_for_unit("secrets.service")
machine.wait_for_open_port(9000, timeout=60)
machine.wait_for_open_port(443, "203.0.113.1", timeout=60)

add("GITHUB_TOKEN", REAL, "--site site.test --place 'header Authorization' --for enki")
add("SITE_PASSWORD", PASSWORD, "--site site.test --place 'form /session password' --place 'json /api/session user.password' --for enki")
fake, password = fakes("enki")["GITHUB_TOKEN"], fakes("enki")["SITE_PASSWORD"]
bearer = f"-H 'Authorization: Bearer {fake}'"

with subtest("an agent finds fakes of the same shape, without a restart, and another user finds none"):
    assert fake.startswith("ghp_") and len(fake) == len(REAL) and fake != REAL
    assert len(password) == len(PASSWORD) and password != PASSWORD
    assert fakes("ninshubur") == {}

with subtest("1: the header becomes real, by curl, git, gh, Python and http-client"):
    for version in ["2", "1.1"]:
        said = succeed("enki", f"curl -sS -i --http{version} {bearer} https://site.test/echo")
        assert "HTTP/1.1 200 OK" in said and f"Bearer {fake}" in said, said
        assert received()[0]["headers"]["Authorization"] == f"Bearer {REAL}"
    run("enki", f"git ls-remote https://someone:{fake}@site.test/repository")
    import base64
    assert received()[-1]["headers"]["Authorization"] == "Basic " + base64.b64encode(f"someone:{REAL}".encode()).decode()
    run("enki", f"GH_HOST=site.test GH_ENTERPRISE_TOKEN={fake} gh api something")
    assert received()[-1]["headers"]["Authorization"] == f"token {REAL}"
    for program in ["import urllib.request as u; u.urlopen(u.Request(U, headers=H))", "import requests; requests.get(U, headers=H).raise_for_status()"]:
        succeed("enki", f"""python3 -c 'U = "https://site.test/python"; H = {{"Authorization": "Bearer {fake}"}}; {program}'""")
        assert received()[-1]["headers"]["Authorization"] == f"Bearer {REAL}"
    # the second on the first's connection, if that stays open
    assert succeed("enki", f"http-client https://site.test/http-client {fake}").count(f"Bearer {fake}") == 2
    assert [request["headers"]["Authorization"] for request in received()] == [f"Bearer {REAL}"] * 2

with subtest("1: everywhere else the fake stays the fake"):
    succeed("enki", f"curl -sS https://site.test/gists?{fake} -H 'X-Other: {fake}' -d '{{\"public\": \"{fake}\"}}'")
    succeed("enki", f"curl -sS https://site.test/session --data-urlencode 'note={password}' --data-urlencode 'password=my {password}'")
    succeed("enki", f"curl -sS https://site.test/elsewhere --data-urlencode 'password={password}'")
    succeed("enki", f"curl -sS https://site.test/session?a=b --data-urlencode 'password={password}'")
    succeed("enki", f"curl -sS https://site.test/api/session --json '{{\"password\": \"{password}\", \"user\": \"{password}\"}}'")
    succeed("enki", f"curl -sS {bearer} https://other.test/")
    succeed("enki", f"curl -sS -H 'Authorization: Bearer {password}' https://site.test/")
    there = json.dumps(received())
    assert REAL not in there and PASSWORD not in there and "Rea1" not in there and "stap1e" not in there, there

with subtest("1: a field of a form or of JSON becomes real at its path"):
    from urllib.parse import parse_qs
    succeed("enki", f"curl -sS https://site.test/session --data-urlencode 'note={password}' --data-urlencode 'password={password}'")
    assert parse_qs(received()[0]["body"]) == {"note": [password], "password": [PASSWORD]}
    succeed("enki", f"curl -sS https://site.test/api/session --json '{{\"user\": {{\"password\": \"{password}\"}}, \"note\": \"{password}\"}}'")
    assert json.loads(received()[0]["body"]) == {"user": {"password": PASSWORD}, "note": password}

with subtest("2: the site is who it says, and one name is the same everywhere"):
    add("BAD_TOKEN", REAL[::-1].replace("_", ""), "--site bad.test --place 'header Authorization' --for enki")
    said = succeed("enki", f"curl -sS -i -H 'Authorization: Bearer {fakes('enki')['BAD_TOKEN']}' https://bad.test/")
    assert "502" in said, said
    assert "421" in succeed("enki", f"curl -sS -i {bearer} -H 'Host: other.test' https://site.test/")
    assert "421" in succeed("enki", f"curl -sS -i --http1.1 {bearer} --request-target https://site.test/ -H 'Host: other.test' https://site.test/")
    # the name in TLS is another than the one connected to, in both directions
    for asked, connected in [("site.test", "other.test"), ("other.test", "site.test"), ("site.test", "203.0.113.1")]:
        succeed("enki", f"curl -sS {bearer} --connect-to {asked}:443:{connected}:443 https://{asked}/")
    machine.succeed("test -e /tmp/received")
    there = json.dumps(received())
    assert REAL not in there and fake in there, there
    # HTTP without TLS to the site's port
    run("enki", f"curl -sS -m 5 -p {bearer} -x $HTTPS_PROXY http://site.test:443/")
    run("enki", f"curl -sS -m 5 {bearer} -x $HTTPS_PROXY http://site.test/")
    machine.succeed("! test -e /tmp/received")

with subtest("3: a real value in an answer is the fake again, however it is written, compressed or cut"):
    expected = succeed("enki", f"curl -sS {bearer} https://site.test/written/plain")
    assert expected.splitlines()[0] == fake and "Rea1" not in expected
    for version in ["2", "1.1"]:
        for how in ["gzip", "br", "pieces"]:
            assert succeed("enki", f"curl -sS --http{version} --compressed {bearer} https://site.test/written/{how}") == expected, how
    status, said = run("enki", f"curl -sS {bearer} https://site.test/written/zstd")
    assert status != 0 and "unasked" not in said, said
    import base64
    for before in range(3):
        real = base64.b64encode(b"x" * before + REAL.encode()).decode()
        assert real[4:-4] not in expected
    assert f"x-said: {fake}" in succeed("enki", f"curl -sS -i {bearer} https://site.test/echo").lower().replace(fake.lower(), fake)

with subtest("3: nor is it in what isn't quite HTTP, or in an error"):
    machine.wait_for_open_port(443, "203.0.113.3", timeout=60)
    add("RAW_TOKEN", REAL.replace("Va1ue", "0ther"), "--site raw.test --place 'header Authorization' --for enki")
    for path in ["line", "header", "length", "reason", "hints", "gzip", "upgrade", "chunk", "after"]:
        status, said = run("enki", f"curl -sS -i -m 10 --http1.1 -H 'Authorization: Bearer {fakes('enki')['RAW_TOKEN']}' https://raw.test/{path} | cat -v")
        print(path, status, said)
        assert "Rea1" not in said, (path, said)
    # what can't be read, or is a part of something, has no answer
    raw = fakes("enki")["RAW_TOKEN"]
    for path in ["encodings", "transfer", "part", "processing"]:
        status, said = run("enki", f"curl -sS -i -m 10 -H 'Authorization: Bearer {raw}' -H 'Range: bytes=0-11' https://raw.test/{path}")
        assert status != 0 and said.count("HTTP/1.1") == 1, (path, said)
    machine.succeed("rm -f /tmp/received")
    assert f"location: https://other.test/{raw}" in succeed("enki", f"curl -sS -i -H 'Authorization: Bearer {raw}' https://raw.test/redirect").lower().replace(raw.lower(), raw)
    machine.succeed("! test -e /tmp/received")
    succeed("enki", f"curl -sS --location-trusted -H 'Authorization: Bearer {raw}' https://raw.test/redirect")
    assert [(request["path"], request["headers"]["Authorization"]) for request in received()] == [(f"/{raw}", f"Bearer {raw}")]
    machine.succeed("secret remove RAW_TOKEN")

with subtest("3, 7: events come as they are sent"):
    said = succeed("enki", f"curl -sS -N {bearer} https://site.test/events | while read -r line; do echo \"$(date +%s) $line\"; done")
    times = [int(line.split()[0]) for line in said.splitlines() if "data:" in line]
    assert len(times) == 4 and times[-1] - times[0] >= 2 and fake in said, said

with subtest("4: a fake is of no use to another user"):
    machine.succeed("rm -f /tmp/received")
    succeed("ninshubur", f"curl -sS {bearer} https://site.test/")
    # nor where the user has a secret of its own at the site, so that its connection is opened
    add("OWN_TOKEN", "an0therSecret0fNinshubur", "--site site.test --place 'header Authorization' --for ninshubur")
    succeed("ninshubur", f"curl -sS {bearer} https://site.test/")
    succeed("ninshubur", f"curl -sS -H 'Authorization: Bearer {fakes('ninshubur')['OWN_TOKEN']}' https://site.test/")
    assert [request["headers"]["Authorization"] for request in received()] == [f"Bearer {fake}"] * 2 + ["Bearer an0therSecret0fNinshubur"]

with subtest("6: the loopback, local networks and the mesh are refused"):
    for address in ["127.0.0.1", "localhost", "local.test", "mesh.test", "192.168.1.1", "10.99.0.1"]:
        status, said = run("enki", f"curl -sS -k --noproxy '' https://{address}/")
        assert status != 0, (address, said)
    machine.succeed("! test -e /tmp/received")

with subtest("7: websockets, and large bodies both ways"):
    program = f'''
import aiohttp, asyncio, ssl
async def main():
    async with aiohttp.ClientSession(trust_env=True) as session:
        async with session.ws_connect("wss://site.test/socket", autoping=False, headers={{"Authorization": "Bearer {fake}"}}) as socket:
            for word in ["one", "two", "ping", "close"]:
                await socket.send_str(word)
                got = await socket.receive()
                print(got.data, got.extra)
asyncio.run(main())
'''
    machine.succeed(f"cat > /tmp/talk.py <<'EOF'\n{program}\nEOF")
    said = succeed("enki", "python3 /tmp/talk.py").splitlines()
    assert said == [f"one {fake} ", f"two {fake} ", f"b'{fake}' ", f"1000 {fake}"], said
    machine.succeed("head -c 300M /dev/urandom > /tmp/large && chmod 644 /tmp/large")
    for version in ["2", "1.1"]:
        succeed("enki", f"curl -sS --http{version} {bearer} -T /tmp/large https://site.test/upload -o /dev/null")
        arrived = received()[-1]
        assert arrived["size"] == 300 << 20 and arrived["sha256"] == machine.succeed("sha256sum /tmp/large").split()[0]
        assert succeed("enki", f"curl -sS --http{version} https://site.test/large | sha256sum") == succeed("enki", "curl -sS --noproxy '*' --cacert /etc/ssl/certs/ca-certificates.crt https://site.test/large | sha256sum")
    machine.succeed("rm -f /tmp/received")
    # what is sent faster than it is read waits where it is, and not in the proxy
    machine.succeed("systemctl restart secrets")
    succeed("enki", f"curl -sS {bearer} -T /tmp/large https://site.test/slow -o /dev/null")
    succeed("enki", "curl -sS --limit-rate 50M https://site.test/large -o /dev/null")
    peak = int(machine.succeed("systemctl show -P MemoryPeak secrets"))
    assert peak < 150 << 20, peak
    machine.succeed("rm -f /tmp/received")
    print("memory", machine.succeed("grep VmRSS /proc/$(systemctl show -P MainPID secrets)/status"))

with subtest("the browser: a filled-in password becomes real as the form is sent, and another site's page can't spend a fake"):
    machine.succeed("""cat > /tmp/ask.py <<'EOF'
import cbor2, http.client, json, socket, sys
def ask(method, question):
    connection = http.client.HTTPConnection("computer")
    connection.sock = socket.socket(socket.AF_UNIX)
    connection.sock.connect("/run/computer/enki/browser.sock")
    connection.request("POST", "/" + method, cbor2.dumps(question))
    right, answer = cbor2.loads(connection.getresponse().read())
    return answer if right else sys.exit(str(answer))
window = ask("open", sys.argv[1])
print(ask("text", window))
for act in json.loads(sys.argv[2]):
    print(ask("act", [window, act]))
EOF""")
    acts = [[1, [0, "Password"], password], [1, [0, "Note"], password], [0, [0, "Sign in"]]]
    print(succeed("enki", f"python3 /tmp/ask.py https://site.test/login {shlex.quote(json.dumps(acts))}"))
    sent = [parse_qs(request["body"]) for request in received() if request["path"] == "/session"]
    assert sent == [{"note": [password], "password": [PASSWORD]}], sent
    # the other site's page is let in by the site, but what it sends is the fake
    print(succeed("enki", f"python3 /tmp/ask.py https://other.test/thief?fake={fake} '[[6]]'"))
    stolen = [request for request in received() if request["path"] == "/stolen"]
    assert stolen and all(request["headers"].get("Authorization") == f"Bearer {fake}" for request in stolen), stolen

with subtest("replacing and removing reach the agent at once, and the operator's socket is the operator's"):
    machine.fail("runuser -u enki -- secret list")
    machine.fail("printf short | secret add SHORT --site site.test --place 'header Authorization' --for enki")
    machine.fail("printf %s longenough1234567 | secret add WIDE --site '*.test' --place 'header Authorization' --for enki")
    machine.succeed("systemctl restart secrets")
    assert fakes("enki")["GITHUB_TOKEN"] == fake
    add("GITHUB_TOKEN", REAL.replace("Rea1", "New2"), "--site site.test --place 'header Authorization' --for enki")
    new = fakes("enki")["GITHUB_TOKEN"]
    succeed("enki", f"curl -sS -H 'Authorization: Bearer {new}' https://site.test/")
    assert "New2" in received()[0]["headers"]["Authorization"]
    machine.succeed("secret remove GITHUB_TOKEN")
    assert "GITHUB_TOKEN" not in fakes("enki")
    listed = machine.succeed("secret list")
    assert "SITE_PASSWORD: at site.test" in listed and PASSWORD not in listed, listed

with subtest("5: no value is anywhere but in the proxy's file, which only it reads, with the authority's key"):
    machine.fail("runuser -u enki -- ls /data/secrets")
    assert machine.succeed("find /data/secrets -type f ! -perm 600 -o -type d ! -perm 700") == ""
    for value in [REAL, PASSWORD, "New2Va1ue"]:
        machine.succeed(f"! journalctl --no-pager | grep -F {shlex.quote(value)}")
        machine.succeed(f"! grep -rlF {shlex.quote(value)} /run /var/log /tmp/ask.py /etc 2>/dev/null")
    # the machine as a whole doesn't trust the authority
    machine.fail("grep -qF \"$(sed -n 2p /run/secrets-proxy/authority.pem)\" /etc/ssl/certs/ca-certificates.crt")
    print(machine.succeed("journalctl --no-pager -u secrets"))
