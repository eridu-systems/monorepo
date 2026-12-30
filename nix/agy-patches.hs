-- | Patches the pinned agy binary (1.5.16; offsets are file offsets, which are virtual addresses in the first segment): @agy-patches EXECUTABLE@. It fails when any of the bytes it patches isn't what it expects, as in another version they won't be.
--
-- Not patched: the CLI drops a result's @resource_link@ and @structuredContent@ (the tool shim sends only text and images). No live check shows that the API accepts HARM_CATEGORY_CIVIC_INTEGRITY, which its documentation marks deprecated.
--
-- For another version: @google3/…@ function names are in the Go @pclntab@, whose entries are relative to the text start (0x734d080 in 1.5.16). The output limit's site is found by disassembling @BuildGenerateContentRequest@ and @ccpa.BuildRequest@ and checking that a constant stored there changes @maxOutputTokens@.
module Main (main) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO

-- | A function, where it is, what it begins with, and how far from there which bytes become which. What it has there is checked as far as it is told.
data Patch = Patch {function :: String, entry :: Int, start :: ByteString, at :: Int, old :: ByteString, new :: ByteString}

main :: IO ()
main = do
    [path] <- getArgs
    binary <- ByteString.readFile path
    edits <- either die pure ((<>) <$> traverse (timeout binary) [0xb9, 0xba] <*> traverse (checked binary) patches)
    withBinaryFile path ReadWriteMode \file ->
        traverse_ (\(at, new) -> hSeek file AbsoluteSeek (toInteger at) >> ByteString.hPut file new) edits

checked :: ByteString -> Patch -> Either String (Int, ByteString)
checked binary patch
    | not (patch.start `ByteString.isPrefixOf` ByteString.drop patch.entry binary) = Left (patch.function <> " isn't where it was")
    | not (patch.old `ByteString.isPrefixOf` ByteString.drop site binary) = Left (patch.function <> " has other code where it is patched")
    | otherwise = Right (site, patch.new)
  where
    site = patch.entry + patch.at

-- | MCP tool calls get ten years instead of the 180 seconds the CLI's @callToolTimeout@ falls back to: the fallback is a @movabs@ of 180e9 nanoseconds into rcx or rdx, the last byte of whose instruction this is given, after a two-byte jump over the configured timeout's value.
timeout :: ByteString -> Int -> Either String (Int, ByteString)
timeout binary register = case ByteString.breakSubstring code binary of
    (before, found)
        | not (ByteString.null found), ByteString.null (snd (ByteString.breakSubstring code (ByteString.drop 1 found))) -> Right (ByteString.length before + 4, nanoseconds (10 * 365 * 24 * 3600))
    _ -> Left "the tool call timeout isn't in the binary exactly once for each register"
  where
    code = hex "eb 0a 48" <> ByteString.singleton (fromIntegral register) <> nanoseconds 180
    nanoseconds seconds = littleEndian 8 (seconds * 10 ^ (9 :: Int))

hex :: String -> ByteString
hex = ByteString.pack . map (read . ("0x" <>)) . words

littleEndian :: Int -> Int -> ByteString
littleEndian size value = ByteString.pack [fromIntegral (value `shiftR` (8 * byte)) | byte <- [0 .. size - 1]]

-- | An instruction at an address, whose operand is another address relative to its end.
relative :: String -> Int -> Int -> ByteString
relative instruction at target = hex instruction <> littleEndian 4 (target - at - ByteString.length (hex instruction) - 4)

patches :: [Patch]
patches =
    [ -- It returns at once: no second request per new conversation, to gemini-3.1-flash-lite-preview, for a title.
      Patch "maybeGenerateConversationTitle" 0x9dc2a60 (hex "4c 8d 64 24 98 4d 3b 66 10 0f 86 a2 06 00 00 55 48 89 e5 48 81 ec e0 00") 0 "" (hex "c3")
    , -- So does this: a resumed conversation isn't told by a system message that its subagents were stopped.
      Patch "sendRecoveryMessage" 0x9da5da0 (hex "4c 8d 64 24 f0 4d 3b 66 10 0f 86 7a 01 00 00 55 48 89 e5 48 81 ec 88 00") 0 "" (hex "c3")
    , -- It returns its text as it is: a tool's result longer than 10240 characters isn't cut to its last 10240 with a note that the rest is in a file.
      Patch "truncateOutput" 0x9bc1340 (hex "4c 8d 64 24 a0 4d 3b 66 10 0f 86 a2 02 00 00 55 48 89 e5 48 81 ec d8 00 00 00 48 89 84 24 e8 00 00 00 48 89 bc 24 00 01 00 00 48 39 cb 0f 8e 7c 02 00 00") 0x2d "" (hex "e9 7d 02 00 00 90")
    , -- It keeps every media part in the result: its jump over parts larger than a limit (somewhere near 10 KB: images of 7.6 KB reach the model, of 11 KB don't) is a pair of nops, so that an image reaches the model as `inlineData` beside the CLI's note that it was written to a file, whatever its size.
      Patch "offloadMedia" 0x9be4600 (hex "4c 8d a4 24 40 ff ff ff 4d 3b 66 10 0f 86 f3 07 00 00 55 48 89 e5 48 81 ec 38 01 00 00") 0x4e3 "" (hex "90 90")
    , -- It returns false: no automatic compaction of the history (a summary request and a `<CONTEXT_SUMMARY>` conversation) once a request is past the token threshold. The context summary hook is its only caller.
      Patch "checkpointNeeded" 0x8da3640 (hex "4c 8d 64 24 d0 4d 3b 66 10 0f 86 c8 03 00 00 55 48 89 e5 48 81 ec a8 00") 0 "" (hex "31 c0 31 db 31 c9 c3")
    , -- It returns at once: past a budget of tokens (20000 by default, at three bytes a token) it leaves the largest tools and rules out of the request, and says nothing.
      Patch "truncateItemsToFit" 0x8e2b700 "" 0 "" (hex "c3")
    , -- It builds the history of a request from its end back until the tokens of the model's context limit are spent, and has a limit of 2^31-1: once the API reports a prompt past the limit, it drops the start of the history.
      Patch "DefaultSerializer.serialize" 0x991ed40 (hex "4c 8d a4 24 90 fd ff ff 4d 3b 66 10 0f 86 49 14 00 00 55 48 89 e5 48 81") 0x4c (hex "48 89 f2 4c 29 c6 48 85 f6 41 b8 00 00 00 00 49 0f 4c f0") (hex "ba ff ff ff 7f 89 d6 90 90 90 90 90 90 90 90 90 90 90 90")
    , -- It takes its exhausted-budget branch whatever the attempt (a jump over the comparison of the attempt with the budget, and the count in the message set to 1): no user message with the error and a new request after a stop for the safety filters, the output limit, a malformed call or a generation error.
      resolveModelOutput 0x28f (hex "0f 8e cf 00 00 00") (hex "e9 d0 00 00 00 90")
    , resolveModelOutput 0x38e (hex "48 8b 44 24 38") (hex "b8 01 00 00 00")
    , -- A user message reaches the model as it is: this returns its content without the tag (its only callers wrap the message in <USER_REQUEST>, the turn's metadata in <ADDITIONAL_METADATA> and a change of the model in <USER_SETTINGS_CHANGE>) ...
      Patch "formatWithXMLTag" 0x992ef00 (hex "49 3b 66 10 0f 86 ee 00 00 00 55 48 89 e5 48 83 ec 68 48 89 44 24 78 48") 0x52 (hex "48 89 44 24 60") (hex "c9 c3 90 90 90")
    , -- ... and this skips the metadata and the settings change.
      serializeUserInput 0x12f9
    , serializeUserInput 0x140b
    , -- An MCP tool is as the client declared it: no `This is a tool from the X MCP server.` before its description (the jump over it, which the CLI takes when it is told so, is always taken in the three functions that make it) ...
      Patch "NewMcpToolConverter" 0x98dbd20 (hex "49 3b 66 10 0f 86 2c 02 00 00 55 48 89 e5 48 83 ec 60 48 89 44 24 70 48") 0x54 (hex "0f 85 9e 00 00 00") (hex "e9 9f 00 00 00 90")
    , Patch "newToolCallerWithInstance" 0x9c71ee0 (hex "4c 8d 64 24 f0 4d 3b 66 10 0f 86 21 03 00 00 55 48 89 e5 48 81 ec 88 00") 0xf3 (hex "0f 85 a2 00 00 00") (hex "e9 a3 00 00 00 90")
    , Patch "newMcpAppTool" 0x9cd8b20 (hex "4c 8d 64 24 a0 4d 3b 66 10 0f 86 63 04 00 00 55 48 89 e5 48 81 ec d8 00") 0x1e2 (hex "74 0b") (hex "90 90")
    , -- ... and no required `toolSummary` in its schema: this returns the schema it is given.
      Patch "AddIntentFieldsToSchema" 0x9bbdc60 (hex "49 3b 66 10 76 68 55 48 89 e5 48 83 ec 18 40 88 7c 24 40 48 89 5c 24 30") 0 "" (hex "31 ff 31 f6 c3")
    , -- A tool's result is the client's text: this always chooses the decorator that does nothing, so the result isn't headed by "Created At: …\nCompleted At: …" ...
      Patch "newToolTimestampDecorator" 0x9bc16c0 (hex "90 48 85 c0 74 06 48 8b 50 20 eb 02 31 d2 48 85 d2 74 1b 48 8b 52 30 48") 0x20 (hex "74 0c") (hex "eb 0c")
    , -- ... and the format of a failure, `Encountered error in tool execution: %s`, is its last two bytes, `%s`.
      Patch "toolStepOutput" 0x9926e60 (hex "4c 8d 64 24 e0 4d 3b 66 10 0f 86 7c 02 00 00 55 48 89 e5 48 81 ec 98 00") 0x105 (hex "48 8d 05 54 84 dd fc bb 27 00 00 00") (hex "48 8d 05 79 84 dd fc bb 02 00 00 00")
    , Patch "stepResultToString" 0x9932160 (hex "49 3b 66 10 0f 86 40 01 00 00 55 48 89 e5 48 83 ec 38 48 85 c0 74 05 8b") 0xcf (hex "48 8d 05 8a d1 dc fc bb 27 00 00 00") (hex "48 8d 05 af d1 dc fc bb 02 00 00 00")
    , -- With `AGY_CLI_DISABLE_SAFETY_FILTERING` set, every harm category of the request is at BLOCK_NONE (harassment, hate speech, sexually explicit, dangerous content, civic integrity) where the CLI sets dangerous content alone. The five settings and the slice that points at them are one block, typed as six settings, the first of which holds the five pointers. The CLI builds its requests in two functions: this one with an API key, whose settings are of strings ...
      buildGenerateContentRequest
        0x153b
        (hex "b8 08 00 00 00 48 8d 1d 31 46 6b 02 b9 01 00 00 00 e8 2f 58 1a fd 48 89 84 24 10 03 00 00 b8 30 00 00 00 48 8d 1d a3 6c")
        (hex "b8 20 01 00 00 48 8d 1d c1 6c c0 02 b9 01 00 00 00 e8 af e6 20 fd 4c 8d 50 30 48 8d 35 87 00 00 00 4c 8d 05 84 79 36 fc 31 c9 48 63 14 8e 48 01 f2 49 89 12 0f b6 54 0e 14 49 89 52 08 4d 89 42 20 49 c7 42 28 0a 00 00 00 4c 89 14 c8 49 83 c2 30 ff c1 83 f9 05 75 d2 48 8b 94 24 a8 02 00 00 48 8b b2 a8 00 00 00 48 8d 3d 47 de bd 06 83 3f 00 74 0c e8 8d 91 21 fd 49 89 03 49 89 73 08 48 89 82 a8 00 00 00 48 c7 82 b0 00 00 00 05 00 00 00 48 c7 82 b8 00 00 00 05 00 00 00 e9 24 00 00 00 90 90 90 90 90 90 90 78 3d 49 fc 91 1e 4a fc 09 8a 4e fc 28 8a 4e fc 08 0c ac fc 18 19 1f 1f 1d")
    , -- ... and `ccpa.BuildRequest` with a Google login, whose settings are of enums (categories 1 to 5, threshold 4).
      buildRequest
        0x13f8
        (hex "b8 08 00 00 00 48 8d 1d 64 82 9b 03 b9 01 00 00 00 e8 12 78 4d fe")
        -- mov eax,240; lea rbx,[the setting's type]; mov ecx,1; call runtime.mallocgc
        ( hex "b8 f0 00 00 00"
            <> relative "48 8d 1d" 0x8e9c2dd 0xd090958
            <> hex "b9 01 00 00 00"
            <> relative "e8" 0x8e9c2e9 0x73dc980
            -- for ecx from 5 to 1: the setting at rax+40*ecx is of category ecx and threshold 4, and the pointer at rax+8*ecx-8 is to it
            <> hex "b9 05 00 00 00 48 8d 14 89 48 8d 14 d0 89 4a 08 c7 42 0c 04 00 00 00 48 89 54 c8 f8 ff c9 75 e5"
            -- mov rcx,rax; mov eax,5; mov rsi,[rsp+0x458]; jmp to where the slice is used
            <> hex "48 89 c1 b8 05 00 00 00 48 8b b4 24 58 04 00 00"
            <> relative "e9" 0x8e9c31e 0x8e9c362
        )
    , -- The request's `maxOutputTokens` (the model's own limit) is the number in the file `max-output-tokens` of the CLI's working directory when that is a smaller positive number: both functions jump, where they store the limit into the generation config, into the body of a function that only a debugger calls. A goroutine isn't preempted in a function of the runtime, which matters as the code has no stack maps. Each has its entry there, which loads the limit into `r10d`, calls `readLimit`, stores the limit and jumps back.
      buildGenerateContentRequest 0x13bf (hex "48 8b 8c 24 b0 00 00 00 89 48 2c") (relative "e9" 0xa1ce13f 0x73e75a0 <> hex "66 0f 1f 44 00 00")
    , buildRequest 0x1196 (hex "48 8b 4c 24 78 89 08") (relative "e9" 0x8e9c076 0x73e75b6 <> hex "66 90")
    , Patch
        "debugCallV2"
        0x73e75a0
        (hex "55 48 89 e5 48 81 ec 98 00 00 00 4c 89 7c 24 20 4c 89 74 24 28 4c 89 6c")
        0
        ""
        -- from BuildGenerateContentRequest: mov r10d,[rsp+0xb0]; call readLimit; mov [rax+0x2c],r10d; jmp
        ( hex "44 8b 94 24 b0 00 00 00"
            <> relative "e8" 0x73e75a8 0x73e75c8
            <> hex "44 89 50 2c"
            <> relative "e9" 0x73e75b1 0xa1ce14a
            -- from BuildRequest: mov r10d,[rsp+0x78]; call readLimit; mov [rax],r10d; jmp
            <> hex "44 8b 54 24 78"
            <> relative "e8" 0x73e75bb 0x73e75c8
            <> hex "44 89 10"
            <> relative "e9" 0x73e75c3 0x8e9c07d
            <> readLimit
        )
    ]
  where
    resolveModelOutput = Patch "resolveModelOutput" 0x8c00c40 (hex "4c 8d 64 24 a0 4d 3b 66 10 0f 86 82 04 00 00 55 48 89 e5 48 81 ec d8 00")
    serializeUserInput at = Patch "serializeUserInput" 0x9928e80 (hex "4c 8d a4 24 08 fd ff ff 4d 3b 66 10 0f 86 fc 1a 00 00 55 48 89 e5 48 81") at (hex "75 1d") (hex "90 90")
    buildGenerateContentRequest = Patch "BuildGenerateContentRequest" 0xa1ccd80 (hex "4c 8d a4 24 20 fb ff ff 4d 3b 66 10 0f 86 86 2d 00 00 55 48 89 e5 48 81")
    buildRequest = Patch "BuildRequest" 0x8e9aee0 (hex "4c 8d a4 24 30 fc ff ff 4d 3b 66 10 0f 86 09 1c 00 00 55 48 89 e5 48 81")

-- | Is @push rax; sub rsp,32; openat(AT_FDCWD, "max-output-tokens", O_RDONLY); read(fd, rsp, 18); close(fd)@ as raw system calls, a loop over the digits into @rdx@, @r10 = rdx@ when @0 < rdx < r10@, @add rsp,32; pop rax; ret@, and the file's name. No file, an empty or non-numeric one, or a number that is not smaller leaves the limit as it was.
readLimit :: ByteString
readLimit =
    hex
        "50 48 83 ec 20 b8 01 01 00 00 48 c7 c7 9c ff ff ff 48 8d 35 5c 00 00 00 31 d2 0f 05 48 85 c0 78 4d \
        \49 89 c0 31 c0 4c 89 c7 48 89 e6 ba 12 00 00 00 0f 05 49 89 c1 b8 03 00 00 00 4c 89 c7 0f 05 31 d2 31 c9 4c 39 c9 7d 18 \
        \0f b6 04 0c 83 e8 30 83 f8 09 77 0c 48 6b d2 0a 48 01 c2 48 ff c1 eb e3 48 85 d2 74 08 4c 39 d2 73 03 49 89 d2 48 83 c4 20 \
        \58 c3 6d 61 78 2d 6f 75 74 70 75 74 2d 74 6f 6b 65 6e 73 00"
