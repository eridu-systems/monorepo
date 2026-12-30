# Patches the text that Claude Code injects into what it sends the model, which no setting turns off, in the JavaScript
# modules that the Bun executable carries.
# Usage: claude-code-patch.py relayer|merkavah EXECUTABLE, which is changed in place; claude-code-patch.py --extract
# EXECUTABLE DIRECTORY writes each module's source below DIRECTORY, to look for code in.
#
# Merkavah has the patches in COMMON alone: its agents are told of their environment and go on after a cut or an output that
# hit the token limit, where relayer's client is to decide on that. It turns the "hasn't heard from you" nudge off by its environment.
#
# Each patch replaces `old` with `new` in the modules' source and must find `old` exactly `count` times, or the build fails:
# another version moves the code. See a new patch's test fail against the unpatched executable first (RELAYER_CLAUDE
# or MERKAVAH_CLAUDE naming the package relayer-claude-code-unpatched).
#
# Bun runs a module from its bytecode, and one without it from its source, which costs over half a second at each start. Modules
# share tables with the rest of their executable's bytecode, so one can't be compiled alone: the Bun in the executable
# compiles them all again, each as an entry point whose imports stay as they are.
#
# From 2.1.339 on, Claude Code is compiled ahead of time to machine code (https://bun.com/blog/bun-v1.5), which these patches can't change.
#
# Claude Code's billing header and "You are a Claude agent, built on Anthropic's Claude Agent SDK." stay in `system`: the
# server tells a subscription's Claude Code request by them. What relayer's flags make unreachable is not patched (hooks,
# plugins, teams, goals, skills, built-in tools, settings sources), nor are the peer and channel message wrappers.
import os
import struct
import subprocess
import sys
import tempfile
from typing import NamedTuple

COMMON = [
    # The environment block doesn't name the directory that Claude Code itself runs in, as a model takes that for its home.
    (
        'let n=lf,r=e.workingDirectory,s=[',
        'let n=lf,r=undefined,s=[',
        1,
    ),
    # A message that arrives during a turn is the user's own text, without "The user sent a new message while you were working:" ...
    (
        'function nvo(e){return`${Uqe}${e}${Rje}`}',
        'function nvo(e){return e}',
        1,
),
    # ... and is a user's message, not one with the role "system" or in <system-reminder> tags.
    (
        'function XCt(e){return e.type==="queued_command"&&!dme(e)&&Qpe(e)}',
        'function XCt(e){return e.type==="queued_command"&&!dme(e)}',
        1,
),
    # A resumed conversation that ends with a user message gets no synthetic "No response requested." reply.
    (
        'Ao.splice(Xr+1,0,al({content:S2}))',
        '0',
        1,
),
    # A conversation that ends with tool results, resumed to go on with the turn, is given a text that is only a space, which a request leaves out
    # ("Continue from where you left off."): the turn needs a message to start from.
    (
        'var Got="Continue from where you left off.";',
        'var Got=" ";',
        1,
),
]

RELAYER = [
    # Attachments (the environment block, the date, the model, MCP instructions, skill listings, the "hasn't heard
    # from you" nudge, token and time reminders, todo and plan reminders, hook output, ...) all become messages in
    # this function: only the user's messages that arrive during a turn are kept.
    (
        'function KCt(e,n){if(typeof e.type!=="string")return;',
        'function KCt(e,n){if(e.type!="queued_command")return;',
        1,
),
    # No messages with the role "system" in the conversation, where the text above would otherwise go.
    (
        'H=r!==void 0&&A3(r),K=H&&!X0s(r)',
        'H=!1,K=!1',
        1,
),
    # `--thinking-display=titles`, which this version doesn't know, is taken ...
    (
        'var wqe=["summarized","omitted","highlights"];',
        'var wqe=["summarized","omitted","highlights","titles"];',
        1,
    ),
    # ... and stays what the request asks for, as "summarized" does, where any other display becomes "updates".
    (
        'if(e==="summarized"||e==="highlights")return"thinking_and_connector_text";',
        'if(e==="summarized"||e==="highlights"||e==="titles")return"thinking_and_connector_text";',
        1,
    ),
    # No empty "system" message that carries the effort of the turn: the effort is also the request's own output_config.
    (
        'function Vat(e,n){let{levels:r,times:s,answered:h}=Ajr(e,n),y=[],S,w;',
        'function Vat(e,n){return e;',
        1,
),
    # An interrupted turn leaves no "[Request interrupted by user]" or "[Request interrupted by user for tool use]".
    (
        'function Lae(e){return C.has(Zs(e))}',
        'function Lae(e){return!0}',
        1,
),
    # No recovery turns, which the client decides on: an output that hit the token limit ("Output token limit hit.
    # Resume directly ...") ...
    (
        'let Le=cr?Rn:Rn+1;if(Le<=kr){',
        'let Le=cr?Rn:Rn+1;if(!1){',
        1,
),
    # ... a stream that was cut ("Your response above was cut off mid-stream. Resume directly ...") ...
    (
        'Be=ju(vn,Dt,B.random);',
        'Be=void 0;',
        1,
),
    # ... a tool call that didn't parse ("The previous response failed to produce a valid tool call. ...") ...
    (
        'let Le=aa(nr);',
        'let Le=!1;',
        1,
),
    # ... and a response of thinking alone ("[Your previous response had no visible output. ...]").
    (
        '!pe.some((Le)=>Le.message.content.some((Be)=>Be.type==="text"&&Be.text.trim().length>0))',
        '!1',
        1,
),
    # User messages with no answer between them (an empty response isn't sent) become one message, and its earlier texts stay as they
    # were sent, where a line break at the end of each would miss the prompt cache.
    (
        'y[y.length-1]={...S,text:S.text+`\n`}',
        'y[y.length-1]={...S,text:S.text}',
        1,
),
    (
        '{...r,text:r.text+`\n`},...n]',
        '{...r,text:r.text},...n]',
        1,
),
    # A call's results reach the model wherever the client has them, a late one too, which would be taken out as a repeated one.
    (
        'function CLn(e,n){return j$t(e)?e:NQs(e,n)}',
        'function CLn(e,n){return e}',
        1,
),
    # The API's wait tool, which RELAYER_WAIT_TOOL has as JSON, is declared after the client's tools ...
    (
        'VN=[...ne.extraToolSchemas??[]]',
        'VN=[...ne.extraToolSchemas??[],...process.env.RELAYER_WAIT_TOOL?[JSON.parse(process.env.RELAYER_WAIT_TOOL)]:[]]',
        1,
),
    # ... and a call of it is left open, for the client to answer.
    (
        'if(!r){let h=ads(e.name',
        'if(!r&&e.name==="wait"){this.tools.push({id:e.id,block:e,assistantMessage:n,status:"executing",isConcurrencySafe:true,pendingProgress:[],pendingBridgeEvents:[],results:[],promise:new Promise(()=>{})});return}if(!r){let h=ads(e.name',
        1,
),
    # A thinking budget stays as it is whatever the request's max_tokens: one cut to fit misses the prompt cache of the messages, for a client
    # that sends a request again with max_tokens 1 to keep that cache warm. With interleaved thinking the API takes a budget over max_tokens.
    # Without one of the client's it is what a max_tokens of 32000 had.
    (
        'let Qf=tea(wt);if(En.type==="enabled"&&En.budgetTokens!==void 0)Qf=En.budgetTokens;Qf=Math.max(1024,Math.min(vE-1,Qf))',
        'let Qf=31999;if(En.type==="enabled"&&En.budgetTokens!==void 0)Qf=En.budgetTokens;Qf=Math.max(1024,Qf)',
        1,
),
    # Tool results reach the model whole, however large: the limit that replaces an MCP result by "Error: result (...) exceeds maximum
    # allowed tokens. Output has been saved to ..." (the check of its size) ...
    (
        'async function GAn(e,n){if(!e)return!1;',
        'async function GAn(e,n){return!1;',
        1,
),
    # ... the limit of a tool result's size that replaces it by "<persisted-output> ... Preview (first 2KB)" ...
    (
        'function AX(e,n,r=sv,o=!1){if(!Number.isFinite(n))return n;',
        'function AX(e,n,r=sv,o=!1){return 1/0;',
        1,
),
    # ... and the limit of all the results in one message, which replaces the largest by the same.
    (
        'v=KSt,R=new Map',
        'v=1/0,R=new Map',
        1,
),
    # An image that comes with a tool's result is not followed by a text of its own with its source and its original size.
    (
        'function XX(e,n){let{originalWidth:r,originalHeight:o,displayWidth:u,displayHeight:s}=e;',
        'function XX(e,n){return null;',
        1,
),
    # An image is compressed only past the API's limit, 10 MB of base64, and scaled down only past 3000 pixels a side. The API takes 8000,
    # but refuses a request of more than 20 images if one of them is over 3000, and agents don't drop old images: the conversation would be
    # stuck. That goes for the CLI's limits for every model ...
    (
        'maxWidth:2000,maxHeight:2000,maxBase64Size:5242880,targetRawSize:3932160',
        'maxWidth:3e3,maxHeight:3e3,maxBase64Size:10485760,targetRawSize:7864320',
        1,
),
    (
        'h={firstParty:2000,bedrock:2000,vertex:2000,foundry:2000,anthropicAws:2000,anthropicGoogleCloud:2000,mantle:2000,gateway:2000}',
        'h={firstParty:3000,bedrock:3000,vertex:3000,foundry:3000,anthropicAws:3000,anthropicGoogleCloud:3000,mantle:3000,gateway:3000}',
        1,
),
    # ... and those of each model, the size that the API scales an image to by itself, are not applied.
    (
        'i=t?fd(t)?.image_limits:void 0,m=void 0',
        'i=void 0,m=void 0',
        1,
),
    # An image over 500 KB is not made a JPEG that is under it ...
    (
        'if(x.length>zY){let _=performance.now();',
        'if(!1){let _=performance.now();',
        1,
),
    # ... and none becomes a WebP, which a feature flag of the service can turn on.
    (
        'function V(){if(q())return"off";',
        'function V(){return"off";',
        1,
),
]

PATCHES = {"merkavah": COMMON, "relayer": COMMON + RELAYER}

# The payload is the end of the executable's last segment, after its length: the modules' contents, the table of modules, further tables
# that begin with a hash for each module, the arguments, OFFSETS and TRAILER. Offsets count from the start of the payload.
TRAILER = b"\n---- Bun! ----\n"
OFFSETS = struct.Struct("<QIIIIII")  # the length up to here, the table and its size, the entry point, the arguments and their size, options
ENTRY = struct.Struct("<13I")  # offset and size of name, source, source map, bytecode, module info and bytecode's path, then the kind
JAVASCRIPT = 0x010101
ORDERED_BYTECODE = 0x2000  # the option that --bytecode-order sets
ROOT = "/$bunfs/root/"


class Module(NamedTuple):
    entry: tuple
    contents: list

    @property
    def name(self):
        return bytes(self.contents[0]).decode()

    @property
    def is_javascript(self):
        return self.entry[12] == JAVASCRIPT


class Payload:
    def __init__(self, executable):
        end = executable.rfind(TRAILER) - OFFSETS.size
        self.offsets = OFFSETS.unpack_from(executable, end)
        length, table, size, entry_point, arguments, arguments_size, self.options = self.offsets
        self.start = end - length
        self.data = memoryview(executable)[self.start : end]
        self.before_table = self.data[:table]
        self.table = self.data[table : table + size]
        self.tables = self.data[table + size : arguments]
        self.arguments = bytes(self.data[arguments : arguments + arguments_size]).decode()
        self.modules = [
            Module(entry, [self.data[entry[at] : entry[at] + entry[at + 1]] for at in range(0, 12, 2)])
            for entry in ENTRY.iter_unpack(self.table)
        ]
        self.entry_point = self.modules[entry_point].name


def patch(sources, patches):
    for old, new, count in patches:
        old, new = old.encode(), new.encode()
        seen = 0
        for name, source in sources.items():
            if old in source:
                seen += source.count(old)
                sources[name] = source.replace(old, new)
        if seen != count:
            sys.exit(f"{old[:60]!r} is in the modules {seen} times, not {count}")


def compile_modules(executable, payload, sources):
    """The payload that the executable's own Bun makes of the sources, with the options that Claude Code is built with."""
    with tempfile.TemporaryDirectory() as directory:
        bun = f"{directory}/bun"
        with open(bun, "wb") as file:
            file.write(with_payload(executable, payload.start, b""))  # without a payload it is plain Bun
        os.chmod(bun, 0o755)
        files = write_sources(sources, f"{directory}/modules")
        # The first is the entry point, and takes the name of the output.
        files.insert(0, files.pop(list(sources).index(payload.entry_point)))
        output = f"{directory}/{payload.entry_point.removeprefix(ROOT)}"
        bun_build = subprocess.run(
            [bun, "build", "--compile", "--bytecode", "--format=esm", "--target=bun", "--external=*", "--minify-whitespace"]
            + ["--no-compile-autoload-dotenv", "--no-compile-autoload-bunfig", "--compile-jit-policy=8"]
            + [f"--compile-exec-argv={payload.arguments}", f"--compile-executable-path={bun}"]
            + [f"--root={directory}/modules", f"--outfile={output}", *files],
            env={"HOME": directory},
        )
        if bun_build.returncode:
            sys.exit(f"Bun has not compiled the modules: exit code {bun_build.returncode}")
        with open(output, "rb") as file:
            built = Payload(file.read())
    if {module.name for module in built.modules} != set(sources):
        sys.exit("Bun has given the modules other names")
    if built.options | ORDERED_BYTECODE != payload.options | ORDERED_BYTECODE:
        sys.exit(f"Claude Code is built with the options {payload.options:#x}, not {built.options:#x}")
    return built


def write_sources(sources, directory):
    files = []
    for name, source in sources.items():
        file = f"{directory}/{name.removeprefix(ROOT).removesuffix('.js')}.js"
        os.makedirs(os.path.dirname(file), exist_ok=True)
        with open(file, "wb") as output:
            output.write(source)
        files.append(file)
    return files


def add_assets(built, assets):
    """The payload with modules that aren't JavaScript added after its own."""
    data = bytearray(built.before_table)

    def align(size, remainder):
        data.extend(bytes((remainder - len(data)) % size))

    entries = b""
    for asset in assets:
        entry = list(asset.entry)
        for field, content in enumerate(asset.contents):
            if content:
                align(64, 56)  # the payload starts 8 bytes past a page
                entry[2 * field] = len(data)
                data += content
                data += b"\0"
        entries += ENTRY.pack(*entry)
    _, table, _, entry_point, _, arguments_size, options = built.offsets
    align(4, table % 4)
    table = len(data)
    hashes = 4 * len(built.modules)
    for part in (built.table, entries, built.tables[:hashes], bytes(4 * len(assets)), built.tables[hashes:]):
        data += part
    arguments = len(data)
    data += built.arguments.encode() + b"\0"
    size = len(built.table) + len(entries)
    return data + OFFSETS.pack(len(data), table, size, entry_point, arguments, arguments_size, options) + TRAILER


def with_payload(executable, start, payload):
    """The executable with another payload in its last segment. What follows it, sections that aren't loaded and the table of sections, moves."""
    (headers,) = struct.unpack_from("<Q", executable, 32)
    (count,) = struct.unpack_from("<H", executable, 56)
    for header in range(headers, headers + 56 * count, 56):
        (kind,) = struct.unpack_from("<I", executable, header)
        offset, _, _, size = struct.unpack_from("<4Q", executable, header + 8)
        if kind == 1 and offset <= start < offset + size:
            break
    old_end = offset + size
    result = executable[: start - 8] + struct.pack("<Q", len(payload)) + payload
    result += bytes(-len(result) % 4096)
    end = len(result)
    struct.pack_into("<2Q", result, header + 32, end - offset, end - offset)
    result += executable[old_end:]
    (sections,) = struct.unpack_from("<Q", result, 40)
    (count,) = struct.unpack_from("<H", result, 60)
    sections += end - old_end
    struct.pack_into("<Q", result, 40, sections)
    for section in range(sections, sections + 64 * count, 64):
        (offset,) = struct.unpack_from("<Q", result, section + 24)
        if offset >= old_end:
            struct.pack_into("<Q", result, section + 24, offset + end - old_end)
        elif offset == start - 8:
            struct.pack_into("<Q", result, section + 32, end - offset)
    return result


if __name__ == "__main__":
    mode, path = sys.argv[1:3]
    with open(path, "rb") as file:
        executable = bytearray(file.read())
    payload = Payload(executable)
    sources = {module.name: bytes(module.contents[1]) for module in payload.modules if module.is_javascript}
    if mode == "--extract":
        write_sources(sources, sys.argv[3])
    else:
        patch(sources, PATCHES[mode])
        built = compile_modules(executable, payload, sources)
        assets = [module for module in payload.modules if not module.is_javascript]
        with open(path, "wb") as file:
            file.write(with_payload(executable, payload.start, add_assets(built, assets)))
