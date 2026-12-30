-- | Patches the text that Claude Code injects into what it sends the model, which no setting turns off, in the JavaScript modules that the Bun executable carries.
--
-- @claude-code-patch EXECUTABLE@ changes it in place; @claude-code-patch --extract EXECUTABLE DIRECTORY@ writes each module's source below DIRECTORY, to look for code in.
--
-- Bun runs a module from its bytecode, and one without it from its source, which costs over half a second at each start. Modules share tables with the rest of their executable's bytecode, so one can't be compiled alone: the Bun in the executable compiles them all again, each as an entry point whose imports stay as they are.
--
-- From 2.1.339 on, Claude Code is compiled ahead of time to machine code (https://bun.com/blog/bun-v1.5), which these patches can't change.
--
-- Claude Code's billing header and "You are a Claude agent, built on Anthropic's Claude Agent SDK." stay in @system@: the server tells a subscription's Claude Code request by them. What relayer's flags make unreachable is not patched (hooks, plugins, teams, goals, skills, built-in tools, settings sources), nor are the peer and channel message wrappers.
module Main (main) where

import Control.Monad (foldM, unless, when)
import Data.Binary.Get (getInt64le, getWord32le, runGet)
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as ByteString.Char8
import Data.ByteString.Lazy qualified as ByteString.Lazy
import Data.Foldable (traverse_)
import Data.List (mapAccumL, partition, sort, sortOn, stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Word (Word32)
import Numeric (showHex)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), die)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import System.Process (createProcess, env, proc, waitForProcess)

-- | What becomes what in the modules' source. Each has to be there exactly once: another version moves the code. See a new patch's test fail against the unpatched executable first (RELAYER_CLAUDE naming the package relayer-claude-code-unpatched).
patches :: [(ByteString, ByteString)]
patches =
    [ -- The environment block doesn't name the directory that Claude Code itself runs in, as a model takes that for its home.
      ("let n=lf,r=e.workingDirectory,s=[", "let n=lf,r=undefined,s=[")
    , -- A message that arrives during a turn is the user's own text, without "The user sent a new message while you were working:" ...
      ("function nvo(e){return`${Uqe}${e}${Rje}`}", "function nvo(e){return e}")
    , -- ... and is a user's message, not one with the role "system" or in <system-reminder> tags.
      ("function XCt(e){return e.type===\"queued_command\"&&!dme(e)&&Qpe(e)}", "function XCt(e){return e.type===\"queued_command\"&&!dme(e)}")
    , -- A resumed conversation that ends with a user message gets no synthetic "No response requested." reply.
      ("Ao.splice(Xr+1,0,al({content:S2}))", "0")
    , -- A conversation that ends with tool results, resumed to go on with the turn, is given a text that is only a space, which a request leaves out
      -- ("Continue from where you left off."): the turn needs a message to start from.
      ("var Got=\"Continue from where you left off.\";", "var Got=\" \";")
    , -- Attachments (the environment block, the date, the model, MCP instructions, skill listings, the "hasn't heard
      -- from you" nudge, token and time reminders, todo and plan reminders, hook output, ...) all become messages in
      -- this function: only the user's messages that arrive during a turn are kept.
      ("function KCt(e,n){if(typeof e.type!==\"string\")return;", "function KCt(e,n){if(e.type!=\"queued_command\")return;")
    , -- No messages with the role "system" in the conversation, where the text above would otherwise go.
      ("H=r!==void 0&&A3(r),K=H&&!X0s(r)", "H=!1,K=!1")
    , -- `--thinking-display=titles`, which this version doesn't know, is taken ...
      ("var wqe=[\"summarized\",\"omitted\",\"highlights\"];", "var wqe=[\"summarized\",\"omitted\",\"highlights\",\"titles\"];")
    , -- ... and stays what the request asks for, as "summarized" does, where any other display becomes "updates".
      ("if(e===\"summarized\"||e===\"highlights\")return\"thinking_and_connector_text\";", "if(e===\"summarized\"||e===\"highlights\"||e===\"titles\")return\"thinking_and_connector_text\";")
    , -- No empty "system" message that carries the effort of the turn: the effort is also the request's own output_config.
      ("function Vat(e,n){let{levels:r,times:s,answered:h}=Ajr(e,n),y=[],S,w;", "function Vat(e,n){return e;")
    , -- An interrupted turn leaves no "[Request interrupted by user]" or "[Request interrupted by user for tool use]".
      ("function Lae(e){return C.has(Zs(e))}", "function Lae(e){return!0}")
    , -- No recovery turns, which the client decides on: an output that hit the token limit ("Output token limit hit.
      -- Resume directly ...") ...
      ("let Le=cr?Rn:Rn+1;if(Le<=kr){", "let Le=cr?Rn:Rn+1;if(!1){")
    , -- ... a stream that was cut ("Your response above was cut off mid-stream. Resume directly ...") ...
      ("Be=ju(vn,Dt,B.random);", "Be=void 0;")
    , -- ... a tool call that didn't parse ("The previous response failed to produce a valid tool call. ...") ...
      ("let Le=aa(nr);", "let Le=!1;")
    , -- ... and a response of thinking alone ("[Your previous response had no visible output. ...]").
      ("!pe.some((Le)=>Le.message.content.some((Be)=>Be.type===\"text\"&&Be.text.trim().length>0))", "!1")
    , -- User messages with no answer between them (an empty response isn't sent) become one message, and its earlier texts stay as they
      -- were sent, where a line break at the end of each would miss the prompt cache.
      ("y[y.length-1]={...S,text:S.text+`\n`}", "y[y.length-1]={...S,text:S.text}")
    , ("{...r,text:r.text+`\n`},...n]", "{...r,text:r.text},...n]")
    , -- A call's results reach the model wherever the client has them, a late one too, which would be taken out as a repeated one.
      ("function CLn(e,n){return j$t(e)?e:NQs(e,n)}", "function CLn(e,n){return e}")
    , -- The API's wait tool, which RELAYER_WAIT_TOOL has as JSON, is declared after the client's tools ...
      ("VN=[...ne.extraToolSchemas??[]]", "VN=[...ne.extraToolSchemas??[],...process.env.RELAYER_WAIT_TOOL?[JSON.parse(process.env.RELAYER_WAIT_TOOL)]:[]]")
    , -- ... and a call of it is left open, for the client to answer.
      ("if(!r){let h=ads(e.name", "if(!r&&e.name===\"wait\"){this.tools.push({id:e.id,block:e,assistantMessage:n,status:\"executing\",isConcurrencySafe:true,pendingProgress:[],pendingBridgeEvents:[],results:[],promise:new Promise(()=>{})});return}if(!r){let h=ads(e.name")
    , -- A thinking budget stays as it is whatever the request's max_tokens: one cut to fit misses the prompt cache of the messages, for a client
      -- that sends a request again with max_tokens 1 to keep that cache warm. With interleaved thinking the API takes a budget over max_tokens.
      -- Without one of the client's it is what a max_tokens of 32000 had.
      ("let Qf=tea(wt);if(En.type===\"enabled\"&&En.budgetTokens!==void 0)Qf=En.budgetTokens;Qf=Math.max(1024,Math.min(vE-1,Qf))", "let Qf=31999;if(En.type===\"enabled\"&&En.budgetTokens!==void 0)Qf=En.budgetTokens;Qf=Math.max(1024,Qf)")
    , -- Tool results reach the model whole, however large: the limit that replaces an MCP result by "Error: result (...) exceeds maximum
      -- allowed tokens. Output has been saved to ..." (the check of its size) ...
      ("async function GAn(e,n){if(!e)return!1;", "async function GAn(e,n){return!1;")
    , -- ... the limit of a tool result's size that replaces it by "<persisted-output> ... Preview (first 2KB)" ...
      ("function AX(e,n,r=sv,o=!1){if(!Number.isFinite(n))return n;", "function AX(e,n,r=sv,o=!1){return 1/0;")
    , -- ... and the limit of all the results in one message, which replaces the largest by the same.
      ("v=KSt,R=new Map", "v=1/0,R=new Map")
    , -- An image that comes with a tool's result is not followed by a text of its own with its source and its original size.
      ("function XX(e,n){let{originalWidth:r,originalHeight:o,displayWidth:u,displayHeight:s}=e;", "function XX(e,n){return null;")
    , -- An image is compressed only past the API's limit, 10 MB of base64, and scaled down only past 3000 pixels a side. The API takes 8000,
      -- but refuses a request of more than 20 images if one of them is over 3000, and agents don't drop old images: the conversation would be
      -- stuck. That goes for the CLI's limits for every model ...
      ("maxWidth:2000,maxHeight:2000,maxBase64Size:5242880,targetRawSize:3932160", "maxWidth:3e3,maxHeight:3e3,maxBase64Size:10485760,targetRawSize:7864320")
    , ("h={firstParty:2000,bedrock:2000,vertex:2000,foundry:2000,anthropicAws:2000,anthropicGoogleCloud:2000,mantle:2000,gateway:2000}", "h={firstParty:3000,bedrock:3000,vertex:3000,foundry:3000,anthropicAws:3000,anthropicGoogleCloud:3000,mantle:3000,gateway:3000}")
    , -- ... and those of each model, the size that the API scales an image to by itself, are not applied.
      ("i=t?fd(t)?.image_limits:void 0,m=void 0", "i=void 0,m=void 0")
    , -- An image over 500 KB is not made a JPEG that is under it ...
      ("if(x.length>zY){let _=performance.now();", "if(!1){let _=performance.now();")
    , -- ... and none becomes a WebP, which a feature flag of the service can turn on.
      ("function V(){if(q())return\"off\";", "function V(){return\"off\";")
    ]

main :: IO ()
main =
    getArgs >>= \case
        [path] -> do
            executable <- ByteString.readFile path
            payload <- either die pure (payloadOf executable)
            let (scripts, assets) = partition isJavaScript payload.modules
            patched <- either die pure (foldM patch [(nameOf script, source script) | script <- scripts] patches)
            built <- compile executable payload patched
            ByteString.Lazy.writeFile path (withPayload executable payload.start (withAssets built assets))
        ["--extract", path, directory] -> do
            payload <- either die pure . payloadOf =<< ByteString.readFile path
            traverse_ (writeSource directory) [(nameOf script, source script) | script <- payload.modules, isJavaScript script]
        _ -> die "usage: claude-code-patch EXECUTABLE | --extract EXECUTABLE DIRECTORY"

patch :: [(FilePath, ByteString)] -> (ByteString, ByteString) -> Either String [(FilePath, ByteString)]
patch sources (old, new)
    | seen == 1 = Right [(name, ByteString.intercalate new pieces) | (name, pieces) <- split]
    | otherwise = Left (show (ByteString.take 60 old) <> " is in the modules " <> show seen <> " times, not once")
  where
    split = fmap (splitOn old) <$> sources
    seen = sum [length pieces - 1 | (_, pieces) <- split]

splitOn :: ByteString -> ByteString -> [ByteString]
splitOn separator text = case ByteString.breakSubstring separator text of
    (before, found)
        | ByteString.null found -> [before]
        | otherwise -> before : splitOn separator (ByteString.drop (ByteString.length separator) found)

-- * The payload

-- | The end of the executable's last segment, after its length: the modules' contents, the table of modules, further tables that begin with a hash for each module, the arguments, 'Offsets' and 'trailer'. Offsets count from the start of the payload.
data Payload = Payload {start :: Int, offsets :: Offsets, contents :: ByteString, modules :: [Module]}

data Offsets = Offsets {table, tableSize, entryPoint, arguments, argumentsSize, options :: Word32}

-- | The offsets and contents of its name, source, source map, bytecode, module info and bytecode's path, then what it is.
data Module = Module {fields :: [(Word32, ByteString)], kind :: Word32}

trailer :: ByteString
trailer = "\n---- Bun! ----\n"

-- | Where Bun has the modules.
root :: FilePath
root = "/$bunfs/root/"

nameOf :: Module -> FilePath
nameOf = ByteString.Char8.unpack . foldMap snd . take 1 . (.fields)

source :: Module -> ByteString
source = foldMap snd . take 1 . drop 1 . (.fields)

isJavaScript :: Module -> Bool
isJavaScript it = it.kind == 0x010101

payloadOf :: ByteString -> Either String Payload
payloadOf executable = case splitOn trailer executable of
    pieces@(_ : _ : _) -> Right Payload{..}
      where
        end = sum (map ByteString.length (init pieces)) + ByteString.length trailer * (length pieces - 2)
        numbers = slice (end - 32) 32 executable
        start = end - 32 - fromIntegral (runGet getInt64le (ByteString.Lazy.fromStrict numbers))
        offsets = case words32 (ByteString.drop 8 numbers) of
            [table, tableSize, entryPoint, arguments, argumentsSize, options] -> Offsets{..}
            _ -> error "a payload has six offsets"
        contents = slice start (end - 32 - start) executable
        modules = map moduleOf (chunks 13 (words32 (part offsets.table offsets.tableSize)))
        part at size = slice (fromIntegral at) (fromIntegral size) contents
        moduleOf entry = Module{fields = [(at, part at size) | [at, size] <- chunks 2 (take 12 entry)], kind = last entry}
    _ -> Left "this is no executable of Bun's"

slice :: Int -> Int -> ByteString -> ByteString
slice at size = ByteString.take size . ByteString.drop at

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks size list = let (now, later) = splitAt size list in now : chunks size later

words32 :: ByteString -> [Word32]
words32 bytes
    | ByteString.null bytes = []
    | otherwise = word32 0 bytes : words32 (ByteString.drop 4 bytes)

word32 :: Int -> ByteString -> Word32
word32 at = runGet getWord32le . ByteString.Lazy.fromStrict . slice at 4

word64 :: Int -> ByteString -> Int
word64 at = fromIntegral . runGet getInt64le . ByteString.Lazy.fromStrict . slice at 8

-- | The payload that the executable's own Bun makes of the sources, with the options that Claude Code is built with.
compile :: ByteString -> Payload -> [(FilePath, ByteString)] -> IO Payload
compile executable payload sources = withSystemTempDirectory "modules" \directory -> do
    let bun = directory </> "bun"
        entry = foldMap nameOf (take 1 (drop (fromIntegral payload.offsets.entryPoint) payload.modules))
        output = directory </> fromMaybe entry (stripPrefix root entry)
        arguments = ByteString.Char8.unpack (slice (fromIntegral payload.offsets.arguments) (fromIntegral payload.offsets.argumentsSize) payload.contents)
    -- without a payload it is plain Bun
    ByteString.Lazy.writeFile bun (withPayload executable payload.start "")
    setFileMode bun 0o755
    -- the first is the entry point, and takes the name of the output
    files <- traverse (writeSource (directory </> "modules")) (sortOn ((/= entry) . fst) sources)
    let options =
            ["build", "--compile", "--bytecode", "--format=esm", "--target=bun", "--external=*", "--minify-whitespace"]
                <> ["--no-compile-autoload-dotenv", "--no-compile-autoload-bunfig", "--compile-jit-policy=8"]
                <> ["--compile-exec-argv=" <> arguments, "--compile-executable-path=" <> bun]
                <> ["--root=" <> directory </> "modules", "--outfile=" <> output]
    (_, _, _, process) <- createProcess (proc bun (options <> files)){env = Just [("HOME", directory)]}
    code <- waitForProcess process
    unless (code == ExitSuccess) (die ("Bun has not compiled the modules: " <> show code))
    built <- either die pure . payloadOf =<< ByteString.readFile output
    unless (sort (map nameOf built.modules) == sort (map fst sources)) (die "Bun has given the modules other names")
    when (withOrder built.offsets.options /= withOrder payload.offsets.options) do
        die ("Claude Code is built with the options " <> showHex payload.offsets.options "" <> ", not " <> showHex built.offsets.options "")
    pure built
  where
    -- the option that --bytecode-order sets
    withOrder = (.|. 0x2000)

writeSource :: FilePath -> (FilePath, ByteString) -> IO FilePath
writeSource directory (name, text) = do
    createDirectoryIfMissing True (takeDirectory file)
    ByteString.writeFile file text
    pure file
  where
    inside = fromMaybe name (stripPrefix root name)
    file = directory </> fromMaybe inside (stripSuffix ".js" inside) <> ".js"
    stripSuffix suffix = fmap reverse . stripPrefix (reverse suffix) . reverse

-- | The payload with modules that aren't JavaScript added after its own.
withAssets :: Payload -> [Module] -> ByteString.Lazy.ByteString
withAssets built assets = mconcat [ByteString.Lazy.fromChunks body, Builder.toLazyByteString end]
  where
    offsets = built.offsets
    before = slice 0 (fromIntegral offsets.table) built.contents
    table = slice (fromIntegral offsets.table) (fromIntegral offsets.tableSize) built.contents
    tables = slice tablesAt (fromIntegral offsets.arguments - tablesAt) built.contents
    tablesAt = fromIntegral (offsets.table + offsets.tableSize)
    (hashes, laterTables) = ByteString.splitAt (4 * length built.modules) tables
    (size, placed) = mapAccumL (\at it -> mapAccumL place at it.fields) (ByteString.length before) assets
    entries = ByteString.Lazy.toStrict . Builder.toLazyByteString $ mconcat [foldMap (\((at, text), _) -> Builder.word32LE at <> word (ByteString.length text)) fields <> Builder.word32LE it.kind | (fields, it) <- zip placed assets]
    padding = zeros ((fromIntegral offsets.table - size) `mod` 4)
    newTable = size + ByteString.length padding
    body = before : concatMap (concatMap snd) placed <> [padding, table, entries, hashes, zeros (4 * length assets), laterTables]
    argumentsAt = sum (map ByteString.length body)
    arguments = slice (fromIntegral offsets.arguments) (fromIntegral offsets.argumentsSize) built.contents <> "\0"
    end =
        Builder.byteString arguments
            <> Builder.word64LE (fromIntegral (argumentsAt + ByteString.length arguments))
            <> foldMap word [newTable, ByteString.length table + ByteString.length entries]
            <> Builder.word32LE offsets.entryPoint
            <> word argumentsAt
            <> foldMap Builder.word32LE [offsets.argumentsSize, offsets.options]
            <> Builder.byteString trailer
    word = Builder.word32LE . fromIntegral
    place at field@(_, text)
        | ByteString.null text = (at, (field, []))
        | otherwise = (there + ByteString.length text + 1, ((fromIntegral there, text), [gap, text, "\0"]))
      where
        -- the payload starts 8 bytes past a page
        gap = zeros ((56 - at) `mod` 64)
        there = at + ByteString.length gap

zeros :: Int -> ByteString
zeros count = ByteString.replicate count 0

-- | The executable with another payload in its last segment. What follows it, sections that aren't loaded and the table of sections, moves.
withPayload :: ByteString -> Int -> ByteString.Lazy.ByteString -> ByteString.Lazy.ByteString
withPayload executable start payload = overwrite edits (ByteString.Lazy.fromStrict (slice 0 (start - 8) executable) <> le64 size <> payload <> ByteString.Lazy.fromStrict (zeros padding <> ByteString.drop oldEnd executable))
  where
    size = fromIntegral (ByteString.Lazy.length payload)
    padding = negate (start + size) `mod` 4096
    end = start + size + padding
    moved = end - oldEnd
    (segment, offset, oldEnd) = case [(at, from, to) | at <- headersOf 32 56 56, word32 at executable == 1, let from = word64 (at + 8) executable; to = from + word64 (at + 32) executable, from <= start, start < to] of
        found : _ -> found
        [] -> error "no segment has the payload"
    edits =
        [(40, le64 (word64 40 executable + moved)), (segment + 32, le64 (end - offset)), (segment + 40, le64 (end - offset))]
            <> concatMap section (headersOf 40 60 64)
    section at
        | from >= oldEnd = [(at + moved + 24, le64 (from + moved))]
        | from == start - 8 = [(at + moved + 32, le64 (end - from))]
        | otherwise = []
      where
        from = word64 (at + 24) executable
    -- where each header of a table is, by where the ELF header has the table's place and their count, and their size
    headersOf table count each = [word64 table executable + each * index | index <- [0 .. fromIntegral (word32 count executable) `mod` 65536 - 1]]
    le64 = Builder.toLazyByteString . Builder.word64LE . fromIntegral

-- | The bytes with others at some offsets.
overwrite :: [(Int, ByteString.Lazy.ByteString)] -> ByteString.Lazy.ByteString -> ByteString.Lazy.ByteString
overwrite edits = go 0 (sortOn fst edits)
  where
    go _ [] bytes = bytes
    go position ((at, new) : later) bytes =
        let (before, rest) = ByteString.Lazy.splitAt (fromIntegral (at - position)) bytes
            size = ByteString.Lazy.length new
         in before <> new <> go (at + fromIntegral size) later (ByteString.Lazy.drop size rest)
