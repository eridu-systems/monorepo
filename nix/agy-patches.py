# Patches the pinned agy binary (1.5.16; offsets are file offsets, which are virtual addresses in the first segment). It
# fails when any of the bytes it patches isn't what it expects, as in another version they won't be.
#
# - MCP tool calls get ten years instead of the 180 seconds the CLI's `callToolTimeout` falls back to: the fallback is a
#   `movabs` of 180e9 nanoseconds into rcx or rdx after a two-byte jump over the configured timeout's value.
# - `(*CascadeManager).maybeGenerateConversationTitle` returns at once: no second request per new conversation, to
#   gemini-3.1-flash-lite-preview, for a title.
# - `(*CascadeManager).sendRecoveryMessage` returns at once: a resumed conversation isn't told by a system message that its
#   subagents were stopped.
# - `tooldecorators.truncateOutput` returns its text as it is: a tool's result longer than 10240 characters isn't cut to its
#   last 10240 with a note that the rest is in a file.
# - `providerToolWrapper.offloadMedia` keeps every media part in the result: its jump over parts larger than a limit of the
#   wrapper (somewhere near 10 KB: images of 7.6 KB reach the model, of 11 KB don't) is a pair of nops, so that an image
#   reaches the model as `inlineData` beside the CLI's note that it was written to a file, whatever its size.
# - `hooks.checkpointNeeded` returns false: no automatic compaction of the history (a summary request and a `<CONTEXT_SUMMARY>`
#   conversation) once a request is past the token threshold. The context summary hook is its only caller.
# - `customizations.truncateItemsToFit` returns at once: past a budget of tokens (20000 by default, at three bytes a token) it
#   leaves the largest tools and rules out of the request, and says nothing.
# - `DefaultSerializer.serialize`, which builds the history of a request from its end back until the tokens of the model's context
#   limit are spent, has a limit of 2^31-1 tokens: once the API reports a prompt past the limit, it drops the start of the history.
# - `core.resolveModelOutput` takes its exhausted-budget branch whatever the attempt (a jump over the comparison of the
#   attempt with the budget, and the count in the message set to 1): no user message with the error and a new request after a
#   stop for the safety filters, the output limit, a malformed call or a generation error.
# - A user message reaches the model as it is: `serializers.formatWithXMLTag` returns its content without the tag (its only
#   callers wrap the message in <USER_REQUEST>, the turn's metadata in <ADDITIONAL_METADATA> and a change of the model in
#   <USER_SETTINGS_CHANGE>), and `serializers.serializeUserInput` skips the metadata and the settings change.
# - An MCP tool is as the client declared it: no `This is a tool from the X MCP server.` before its description (the jump
#   over it, which the CLI takes when it is told so, is always taken in the three functions that make it), and no required
#   `toolSummary` in its schema (`tooldecorators.AddIntentFieldsToSchema` returns the schema it is given).
# - A tool's result is the client's text: `tooldecorators.newToolTimestampDecorator` always chooses the decorator that does
#   nothing, so the result isn't headed by "Created At: …\nCompleted At: …", and the format of a failure, `Encountered error in
#   tool execution: %s`, is its last two bytes, `%s`.
# - With `AGY_CLI_DISABLE_SAFETY_FILTERING` set, every harm category of the request is at BLOCK_NONE (harassment, hate speech,
#   sexually explicit, dangerous content, civic integrity) where the CLI sets dangerous content alone. The five settings and
#   the slice that points at them are one block, typed as six settings, the first of which holds the five pointers. The CLI
#   builds its requests in two functions: `genairequest.BuildGenerateContentRequest` with an API key, whose settings are of
#   strings, and `ccpa.BuildRequest` with a Google login, whose settings are of enums (categories 1 to 5, threshold 4).
#
# - The request's `maxOutputTokens` (the model's own limit) is the number in the file `max-output-tokens` of the CLI's working
#   directory when that is a smaller positive number: both functions jump, where they store the limit into the generation
#   config, into the body of `runtime.debugCallV2`, which only a debugger calls. A goroutine isn't preempted in a function of
#   the runtime, which matters as the code has no stack maps. Each has its entry there, which loads the limit into `r10d`,
#   calls `read_limit`, stores the limit and jumps back. `read_limit` is `push rax; sub rsp,32; openat(AT_FDCWD,
#   "max-output-tokens", O_RDONLY); read(fd, rsp, 18); close(fd)` as raw system calls, a loop over the digits into `rdx`,
#   `r10 = rdx` when `0 < rdx < r10`, `add rsp,32; pop rax; ret`. No file, an empty or non-numeric one, or a number that is
#   not smaller leaves the limit as it was.
#
# Not patched: the CLI drops a result's `resource_link` and `structuredContent` (the tool shim sends only text and images).
# No live check shows that the API accepts HARM_CATEGORY_CIVIC_INTEGRITY, which its documentation marks deprecated.
#
# For another version: `google3/…` function names are in the Go `pclntab`, whose entries are relative to the text start
# (0x734d080 in 1.5.16). The output limit's site is found by disassembling `BuildGenerateContentRequest` and `ccpa.BuildRequest` and checking that
# a constant stored there changes `maxOutputTokens`.
import sys
timeout_seconds = 180
timeout_replacement = (10 * 365 * 24 * 3600 * 10**9).to_bytes(8, "little")
path = sys.argv[1]
read_limit = (
    "50 48 83 ec 20 b8 01 01 00 00 48 c7 c7 9c ff ff ff 48 8d 35 5c 00 00 00 31 d2 0f 05 48 85 c0 78 4d "
    "49 89 c0 31 c0 4c 89 c7 48 89 e6 ba 12 00 00 00 0f 05 49 89 c1 b8 03 00 00 00 4c 89 c7 0f 05 31 d2 31 c9 4c 39 c9 7d 18 "
    "0f b6 04 0c 83 e8 30 83 f8 09 77 0c 48 6b d2 0a 48 01 c2 48 ff c1 eb e3 48 85 d2 74 08 4c 39 d2 73 03 49 89 d2 48 83 c4 20 "
    "58 c3 6d 61 78 2d 6f 75 74 70 75 74 2d 74 6f 6b 65 6e 73 00"
)
data = bytearray(open(path, "rb").read())


def patch(name, entry, expected, at, replacement, old=None):
    expected = bytes.fromhex(expected)
    if data[entry : entry + len(expected)] != expected:
        sys.exit(f"{name} is not at {entry:#x} as expected: {bytes(data[entry : entry + len(expected)]).hex(' ')}")
    replacement = bytes.fromhex(replacement)
    site = bytes(data[entry + at : entry + at + len(replacement)])
    if old is not None and site[: len(bytes.fromhex(old))] != bytes.fromhex(old):
        sys.exit(f"{name} has {site.hex(' ')} at {entry + at:#x}, not {old}")
    data[entry + at : entry + at + len(replacement)] = replacement


def relative(instruction, at, target):
    """The hex of an instruction at an address, whose operand is another address relative to its end."""
    instruction = bytes.fromhex(instruction)
    return (instruction + (target - at - len(instruction) - 4).to_bytes(4, "little", signed=True)).hex(" ")


for register in (b"\xb9", b"\xba"):
    before = b"\xeb\x0a\x48" + register
    pattern = before + (timeout_seconds * 10**9).to_bytes(8, "little")
    if data.count(pattern) != 1:
        sys.exit(f"the tool call timeout is not in the binary exactly once with register {register.hex()}: {data.count(pattern)}")
    at = data.index(pattern)
    data[at : at + len(pattern)] = before + timeout_replacement

patch("maybeGenerateConversationTitle", 0x9DC2A60, "4c 8d 64 24 98 4d 3b 66 10 0f 86 a2 06 00 00 55 48 89 e5 48 81 ec e0 00", 0, "c3")
patch("sendRecoveryMessage", 0x9DA5DA0, "4c 8d 64 24 f0 4d 3b 66 10 0f 86 7a 01 00 00 55 48 89 e5 48 81 ec 88 00", 0, "c3")
patch(
    "truncateOutput",
    0x9BC1340,
    "4c 8d 64 24 a0 4d 3b 66 10 0f 86 a2 02 00 00 55 48 89 e5 48 81 ec d8 00 00 00 48 89 84 24 e8 00 00 00 48 89 bc 24 00 01 00 00 48 39 cb 0f 8e 7c 02 00 00",
    0x2D,
    "e9 7d 02 00 00 90",
)
patch("offloadMedia", 0x9BE4600, "4c 8d a4 24 40 ff ff ff 4d 3b 66 10 0f 86 f3 07 00 00 55 48 89 e5 48 81 ec 38 01 00 00", 0x4E3, "90 90")
patch("checkpointNeeded", 0x8DA3640, "4c 8d 64 24 d0 4d 3b 66 10 0f 86 c8 03 00 00 55 48 89 e5 48 81 ec a8 00", 0, "31 c0 31 db 31 c9 c3")
patch("truncateItemsToFit", 0x8E2B700, "", 0, "c3")
patch(
    "DefaultSerializer.serialize",
    0x991ED40,
    "4c 8d a4 24 90 fd ff ff 4d 3b 66 10 0f 86 49 14 00 00 55 48 89 e5 48 81",
    0x4C,
    "ba ff ff ff 7f 89 d6 90 90 90 90 90 90 90 90 90 90 90 90",
    "48 89 f2 4c 29 c6 48 85 f6 41 b8 00 00 00 00 49 0f 4c f0",
)
patch("resolveModelOutput", 0x8C00C40, "4c 8d 64 24 a0 4d 3b 66 10 0f 86 82 04 00 00 55 48 89 e5 48 81 ec d8 00", 0x28F, "e9 d0 00 00 00 90", "0f 8e cf 00 00 00")
patch("resolveModelOutput", 0x8C00C40, "4c 8d 64 24 a0 4d 3b 66 10 0f 86 82 04 00 00 55 48 89 e5 48 81 ec d8 00", 0x38E, "b8 01 00 00 00", "48 8b 44 24 38")
# Nothing the CLI adds to what the client says reaches the model (see the list at the top).
patch("formatWithXMLTag", 0x992ef00, "49 3b 66 10 0f 86 ee 00 00 00 55 48 89 e5 48 83 ec 68 48 89 44 24 78 48", 0x52, "c9 c3 90 90 90", "48 89 44 24 60")
patch("serializeUserInput", 0x9928e80, "4c 8d a4 24 08 fd ff ff 4d 3b 66 10 0f 86 fc 1a 00 00 55 48 89 e5 48 81", 0x12f9, "90 90", "75 1d")
patch("serializeUserInput", 0x9928e80, "4c 8d a4 24 08 fd ff ff 4d 3b 66 10 0f 86 fc 1a 00 00 55 48 89 e5 48 81", 0x140b, "90 90", "75 1d")
patch("NewMcpToolConverter", 0x98dbd20, "49 3b 66 10 0f 86 2c 02 00 00 55 48 89 e5 48 83 ec 60 48 89 44 24 70 48", 0x54, "e9 9f 00 00 00 90", "0f 85 9e 00 00 00")
patch("newToolCallerWithInstance", 0x9c71ee0, "4c 8d 64 24 f0 4d 3b 66 10 0f 86 21 03 00 00 55 48 89 e5 48 81 ec 88 00", 0xf3, "e9 a3 00 00 00 90", "0f 85 a2 00 00 00")
patch("newMcpAppTool", 0x9cd8b20, "4c 8d 64 24 a0 4d 3b 66 10 0f 86 63 04 00 00 55 48 89 e5 48 81 ec d8 00", 0x1e2, "90 90", "74 0b")
patch("AddIntentFieldsToSchema", 0x9bbdc60, "49 3b 66 10 76 68 55 48 89 e5 48 83 ec 18 40 88 7c 24 40 48 89 5c 24 30", 0x0, "31 ff 31 f6 c3", "49 3b 66 10 76")
patch("newToolTimestampDecorator", 0x9bc16c0, "90 48 85 c0 74 06 48 8b 50 20 eb 02 31 d2 48 85 d2 74 1b 48 8b 52 30 48", 0x20, "eb 0c", "74 0c")
patch("toolStepOutput", 0x9926e60, "4c 8d 64 24 e0 4d 3b 66 10 0f 86 7c 02 00 00 55 48 89 e5 48 81 ec 98 00", 0x105, "48 8d 05 79 84 dd fc bb 02 00 00 00", "48 8d 05 54 84 dd fc bb 27 00 00 00")
patch("stepResultToString", 0x9932160, "49 3b 66 10 0f 86 40 01 00 00 55 48 89 e5 48 83 ec 38 48 85 c0 74 05 8b", 0xcf, "48 8d 05 af d1 dc fc bb 02 00 00 00", "48 8d 05 8a d1 dc fc bb 27 00 00 00")
patch("BuildGenerateContentRequest", 0xa1ccd80, "4c 8d a4 24 20 fb ff ff 4d 3b 66 10 0f 86 86 2d 00 00 55 48 89 e5 48 81", 0x153b, "b8 20 01 00 00 48 8d 1d c1 6c c0 02 b9 01 00 00 00 e8 af e6 20 fd 4c 8d 50 30 48 8d 35 87 00 00 00 4c 8d 05 84 79 36 fc 31 c9 48 63 14 8e 48 01 f2 49 89 12 0f b6 54 0e 14 49 89 52 08 4d 89 42 20 49 c7 42 28 0a 00 00 00 4c 89 14 c8 49 83 c2 30 ff c1 83 f9 05 75 d2 48 8b 94 24 a8 02 00 00 48 8b b2 a8 00 00 00 48 8d 3d 47 de bd 06 83 3f 00 74 0c e8 8d 91 21 fd 49 89 03 49 89 73 08 48 89 82 a8 00 00 00 48 c7 82 b0 00 00 00 05 00 00 00 48 c7 82 b8 00 00 00 05 00 00 00 e9 24 00 00 00 90 90 90 90 90 90 90 78 3d 49 fc 91 1e 4a fc 09 8a 4e fc 28 8a 4e fc 08 0c ac fc 18 19 1f 1f 1d", "b8 08 00 00 00 48 8d 1d 31 46 6b 02 b9 01 00 00 00 e8 2f 58 1a fd 48 89 84 24 10 03 00 00 b8 30 00 00 00 48 8d 1d a3 6c")
patch("BuildGenerateContentRequest", 0xa1ccd80, "4c 8d a4 24 20 fb ff ff 4d 3b 66 10 0f 86 86 2d 00 00 55 48 89 e5 48 81", 0x13bf, relative("e9", 0xa1ce13f, 0x73e75a0) + "66 0f 1f 44 00 00", "48 8b 8c 24 b0 00 00 00 89 48 2c")
patch("BuildRequest", 0x8e9aee0, "4c 8d a4 24 30 fc ff ff 4d 3b 66 10 0f 86 09 1c 00 00 55 48 89 e5 48 81", 0x1196, relative("e9", 0x8e9c076, 0x73e75b6) + "66 90", "48 8b 4c 24 78 89 08")
patch(
    "debugCallV2",
    0x73e75a0,
    "55 48 89 e5 48 81 ec 98 00 00 00 4c 89 7c 24 20 4c 89 74 24 28 4c 89 6c",
    0,
    # from BuildGenerateContentRequest: mov r10d,[rsp+0xb0]; call read_limit; mov [rax+0x2c],r10d; jmp
    "44 8b 94 24 b0 00 00 00" + relative("e8", 0x73e75a8, 0x73e75c8) + "44 89 50 2c" + relative("e9", 0x73e75b1, 0xa1ce14a)
    # from BuildRequest: mov r10d,[rsp+0x78]; call read_limit; mov [rax],r10d; jmp
    + "44 8b 54 24 78" + relative("e8", 0x73e75bb, 0x73e75c8) + "44 89 10" + relative("e9", 0x73e75c3, 0x8e9c07d)
    + read_limit,
)
patch(
    "BuildRequest",
    0x8e9aee0,
    "4c 8d a4 24 30 fc ff ff 4d 3b 66 10 0f 86 09 1c 00 00 55 48 89 e5 48 81",
    0x13f8,
    # mov eax,240; lea rbx,[the setting's type]; mov ecx,1; call runtime.mallocgc
    "b8 f0 00 00 00" + relative("48 8d 1d", 0x8e9c2dd, 0xd090958) + "b9 01 00 00 00" + relative("e8", 0x8e9c2e9, 0x73dc980)
    # for ecx from 5 to 1: the setting at rax+40*ecx is of category ecx and threshold 4, and the pointer at rax+8*ecx-8 is to it
    + "b9 05 00 00 00 48 8d 14 89 48 8d 14 d0 89 4a 08 c7 42 0c 04 00 00 00 48 89 54 c8 f8 ff c9 75 e5"
    # mov rcx,rax; mov eax,5; mov rsi,[rsp+0x458]; jmp to where the slice is used
    + "48 89 c1 b8 05 00 00 00 48 8b b4 24 58 04 00 00" + relative("e9", 0x8e9c31e, 0x8e9c362),
    "b8 08 00 00 00 48 8d 1d 64 82 9b 03 b9 01 00 00 00 e8 12 78 4d fe",
)
open(path, "wb").write(data)
