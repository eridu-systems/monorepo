-- | hk's pages of the agents of a ledger: who there is, and the branch of each, to read and to talk on.
module Merkavah.Pages (
    agents,
    conversation,
    Conversation (..),
    At (..),
    Branch (..),
    Unsent (..),
    linkTo,
    branchAt,
    forkTo,
    forkAt,
    say,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (STM, atomically, check, modifyTVar', newTVarIO, readTVar, retry, writeTVar)
import Control.Exception qualified as Exception
import Control.Monad (filterM, forever, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Foldable (fold, for_, toList)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (diffUTCTime, getCurrentTime)
import GHC.Generics (Generic)
import Hekhal.App (Config, Link, Page (..), World (..), follow, key, pages, whenever, whileAttended)
import Hekhal.Clock (withMinutes)
import Hekhal.LogRow (Unfolded, folding, logRow, shortened)
import Hekhal.Widget hiding (Branch (..))
import Kushim (Entry (..), Event (..), Ledger, Mark (..), Mode (..), Ref (..), Sql (..), Transaction, Where (..), ofKind)
import Kushim qualified
import Merkavah.Agent (awaitOn)
import Merkavah.Event (known, told, woken)
import Merkavah.Fork (forkAsked, nameOf)
import Merkavah.Moment (Moment, instant)
import Merkavah.Moment qualified as Moment
import Merkavah.Pages.Family (Forked (..), beginning, familyOf, watchForks)
import Merkavah.Pages.Log (Passage (..), PassageOn (..), ago, inShort, named, rows, waits)
import Merkavah.Pointing (missing, nowhere, pointed)
import Merkavah.Run qualified as Run
import Merkavah.Standing (Doing (..), Standing (..))
import Merkavah.Watch

-- | Given what the agent of a branch is called on its page, and the person: the agents of the ledgers, each of which is given as 'Run.withOwnLedger' takes it, are at @agents@, for one whom they know by the name, and the branch of each is at 'linkTo' it. `o` on something there begins a fork from it, with what is typed next.
agents :: (Mark -> Text) -> Text -> [FilePath] -> Config
agents called me ledgers = pages addresses <> key "o" "fork"
  where
    addresses = \case
        "agents" -> Just (everyone ledgers)
        link -> do
            begun <- atOf link
            -- an address may have come from anywhere, and opening a file makes it
            ledger <- find ((== (branchOf begun).ledger) . Text.pack) ledgers
            pure (conversation called me (Run.withOwnLedger ledger) begun)

-- | An agent's branch in one of the ledgers.
data Branch = Branch {ledger :: Text, mark :: Mark}
    deriving (Eq, Show)

-- | The address of an agent's branch, such as @agent:\@Nammu/nammu@.
linkTo :: Branch -> Link
linkTo Branch{ledger, mark} = "agent:" <> ledger <> "/" <> mark.name

branchAt :: Link -> Maybe Branch
branchAt link = Text.stripPrefix "agent:" link >>= branchIn

branchIn :: Text -> Maybe Branch
branchIn text = case Text.breakOnEnd "/" text of
    (before, called) | Just ledger <- Text.stripSuffix "/" before -> Just Branch{ledger, mark = Mark called}
    _ -> Nothing

-- | The address of a new fork of the branch from the event, which so many leave already: once one is made there, the next has another.
forkTo :: Branch -> Int -> Ref -> Link
forkTo Branch{ledger, mark} count (Ref hash) = Text.intercalate "/" ["fork:" <> hash, Text.show count, ledger, "→ " <> mark.name]

forkAt :: Link -> Maybe (Branch, Ref)
forkAt link = do
    hash : _ : whose <- Text.splitOn "/" <$> Text.stripPrefix "fork:" link
    Branch{ledger, mark = Mark arrow} <- branchIn (Text.intercalate "/" whose)
    original <- Text.stripPrefix "→ " arrow
    pure (Branch{ledger, mark = Mark original}, Ref hash)

data Everyone = Everyone {agents :: [Agent], trouble :: [Text]}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Everyone) where
    shown page = Some (List (now page.agents, map Words (now page.trouble)))

-- | An agent: what it is on, and what it does or waits for.
data Agent = Agent {link :: Link, called, on, doing :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget Agent where
    shown agent = logRow (Link agent.link (Words (shortened agent.called))) Nothing [Words agent.on, Quiet (Words agent.doing)]
    actions agent = action "open" [follow agent.link]
    name agent = Just agent.link

everyone :: [FilePath] -> Page
everyone ledgers =
    Page
        { start = Everyone [] []
        , world = \here -> whileAttended here \_ -> withMinutes \clock -> watchAll ledgers \standings ->
            whenever ((,) <$> standings <*> clock) \(there, _) -> do
                time <- getCurrentTime
                here.change \page -> (page.agents $= [agentOf time (Branch ledger mark) standing | (ledger, those) <- there, (mark, standing) <- Map.toList those.latest]) <> (page.trouble $= [ledger <> ": " <> why | (ledger, those) <- there, Just why <- [those.behind]])
        }
  where
    agentOf time branch standing = Agent{link = linkTo branch, called = branch.mark.name, on = maybe "" inShort standing.on, doing = doingOf standing.doing <> foldMap ((", " <>) . ago . diffUTCTime time . instant) standing.at}
    doingOf = \case
        Working -> "at work"
        Waiting at what -> waits at what
        Resting -> "at rest"
        Asking question -> "asks: " <> question
        Stuck why -> "gets no answer from its model: " <> inShort why

-- | The agents of each ledger.
watchAll :: [FilePath] -> (STM [(Text, Watched (Map Mark Standing))] -> IO result) -> IO result
watchAll ledgers use = foldr watching (use . sequenceA) ledgers []
  where
    watching ledger next others = watchAgents (Run.withOwnLedger ledger) \standings -> next (others <> [(Text.pack ledger,) <$> standings])

-- | An agent's branch, from its end, and a row to say something to it.
data Conversation = Conversation {at :: At, passages :: [Passage], unfolded :: Unfolded, lanes :: Lanes, sending :: [Unsent], draft :: Text, trouble :: Maybe Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

-- | On a branch, or on none yet: what is said first makes one, a fork of this branch from the event.
data At = On Branch | From Branch Ref
    deriving (Eq)

branchOf :: At -> Branch
branchOf = \case
    On branch -> branch
    From original _ -> original

atOf :: Link -> Maybe At
atOf link = On <$> branchAt link <|> uncurry From <$> forkAt link

instance ToJSON At where
    toJSON = \case
        On branch -> toJSON (linkTo branch)
        From branch event -> toJSON (forkTo branch 0 event)

instance FromJSON At where
    parseJSON value = parseJSON value >>= maybe (fail "it is on no branch") pure . atOf

instance Widget (Place Conversation) where
    shown page = Some (Log mempty (now page.lanes) ([PassageOn (folding page.unfolded (named passage)) passage | passage <- now page.passages], each page.sending, map Words (toList (now page.trouble)), Writing page))

newtype Writing = Writing (Place Conversation)
    deriving (Eq)

instance Widget Writing where
    shown (Writing page) = logRow "" Nothing (Editable page.draft)
    actions (Writing page) = action "send" if Text.all (== ' ') (now page.draft) then [] else [asked (page.sending $~ (<> [Unsent (now page.draft) Nothing Nothing])), page.draft $= ""]

-- | What is said stays on the page until it is on the branch, and if it can't be sent, with the reason. Once it is being sent it has a time, by which it is known there, and refs for the marks in it.
data Unsent = Unsent {text :: Text, at :: Maybe Moment, failure :: Maybe Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Unsent) where
    shown unsent = logRow "" Nothing (markdown (now unsent.text) : map (Some . Words . ("Not sent: " <>)) (toList (now unsent.failure)))
    actions unsent = if isJust (now unsent.failure) then action "send" [asked (unsent.failure $= Nothing)] else mempty

conversation :: (Mark -> Text) -> Text -> Opening -> At -> Page
conversation called me open begun =
    Page
        { start = Conversation{at = begun, passages = [], unfolded = mempty, lanes = mempty, sending = [], draft = "", trouble = Nothing}
        , world = \here -> whileAttended here \away -> whenever ((.at) <$> here.state) \case
            On branch -> withForks \forks -> talking here away forks branch
            From original from -> withForks \forks -> asking here away forks original from
        }
  where
    talking here away forks branch = withMinutes \clock -> watchBranch open branch.mark readable \watched -> do
        recalling here away \text at -> alreadyOn (told me at text)
        let telling = sending here \unsent at -> do
                said <- trying (\ledger -> Kushim.transact ledger (say branch.mark (told me at unsent.text)))
                for_ said \ref -> linking here ref >> atomically (here.state >>= check . notElem unsent . (.sending))
                pure (void said)
            arriving (there, others, _) =
                getCurrentTime >>= \time -> here.change \page ->
                    let said = [entry.event | entry <- toList there.latest, entry.event.kind == "told"]
                     in showing time branch (\count -> Just . forkTo branch count) (toList there.latest) others branch.mark page
                            <> (page.sending $~ filter \unsent -> maybe True (\at -> told me at unsent.text `notElem` said) unsent.at)
                            <> (page.trouble $= there.behind)
        race_ (whenever ((,,) <$> watched <*> forks <*> clock) arriving) (forever telling)
    -- what is typed stays there until it is seen on the fork
    asking here away forks original from = do
        read' <- trying (\ledger -> Kushim.transact ledger (Kushim.at from >> Kushim.query (Kushim.newest 200 readable)))
        here.change \page -> page.trouble $= either Just (const Nothing) read'
        recalling here away \text at -> alreadyOn (forkAsked me at from text)
        time <- getCurrentTime
        -- what it was thinking about then is over
        let past = filter ((/= ".thinking") . (.event.kind)) (either (const []) id read')
            new = Forked{branch = Mark "→", original = original.mark, from}
            arriving others = here.change (showing time original (\_ _ -> Nothing) past (beginning new (Set.fromList (map (.ref) past)) others) new.branch)
            question = sending here \unsent at -> trying \ledger -> do
                asked' <- Kushim.transact ledger (once original.mark (forkAsked me at from unsent.text))
                linking here asked'
                let made = nameOf asked'
                void (awaitOn ledger original.mark (find ((== Just made) . known "branch") <$> Kushim.query (ofKind ".forked")))
                here.change \page -> (page.at $= On original{mark = Mark made}) <> keeping page.at
        race_ (whenever forks arriving) (race_ (forever question) (atomically (here.state >>= check . (/= From original from) . (.at))))
    -- the page has nothing to show before they are known, so that it is where it belongs from the start
    withForks act = do
        forks <- newTVarIO Nothing
        let known' = atomically . writeTVar forks . Just
            watching = forever do
                _ <- trying (\ledger -> watchForks hidden ledger known')
                atomically (modifyTVar' forks (Just . fold))
                threadDelay 10_000_000
        race_ watching (act (readTVar forks >>= maybe retry pure))
    -- what is on a branch, or on what leaves it, and the others beside that
    showing time branch freshOf entries others here' page =
        let linkOf = linkTo . Branch branch.ledger
            passages = rows time called branch.mark (linkOf . Mark) freshOf entries
            refs = Set.fromList (map (.ref) passages)
            -- an event that shows nothing is taken for the one before it that does
            shownBy = Map.fromList (drop 1 (scanl (\(_, before) entry -> (entry.ref, if Set.member entry.ref refs then entry.ref else before)) (Ref "", Ref "") entries))
            nameOn ref = let Ref hash = Map.findWithDefault ref ref shownBy in hash
         in (page.passages $= passages) <> (page.lanes $= lanes (linkOf here') (familyOf linkOf nameOn others here'))
    -- the first that is to be sent, which gets a time before that, by which it is known where it goes
    sending here send = do
        unsent <- atomically (here.state >>= maybe retry pure . find (isNothing . (.failure)) . (.sending))
        let instead new = here.change \page -> page.sending $~ replaced unsent new
        case unsent.at of
            Nothing -> do
                at <- Moment.now
                pointed' <- trying (\ledger -> Kushim.transact ledger ((,) <$> pointed unsent.text <*> missing unsent.text))
                -- with a time, it is sent as it is if one sends it again
                instead (either (\why -> unsent{failure = Just why}) (\(text, lost) -> Unsent text (Just at) (if null lost then Nothing else Just (nowhere lost))) pointed')
            Just at -> send unsent at >>= either (\why -> instead unsent{failure = Just why}) pure
    linking here (Ref hash) = here.linked hash
    -- what has waited for more than five minutes isn't sent any more, unless it has been, and is in the row again
    recalling here away isThere = when (away > 5 * 60) do
        waiting <- atomically ((.sending) <$> here.state)
        late <- filterM (\unsent -> maybe (pure True) (\at -> either (const True) isNothing <$> trying (\ledger -> Kushim.transact ledger (isThere unsent.text at))) unsent.at) waiting
        here.change \page -> (page.sending $~ filter (`notElem` late)) <> (page.draft $~ \draft -> Text.intercalate "\n" (filter (/= "") (map (.text) late <> [draft])))
    trying :: (Ledger -> IO result) -> IO (Either Text result)
    trying act =
        Exception.try (open act) >>= \case
            Right result -> pure (Right result)
            Left why
                | Just stopped <- Exception.fromException @Exception.SomeAsyncException why -> Exception.throwIO stopped
                | otherwise -> pure (Left (Text.pack (Exception.displayException why)))
    replaced one new list = case break (== one) list of
        (before, _ : after) -> before <> [new] <> after
        _ -> list

-- | Says something to the agent on the branch, which wakes it, unless that is said already.
say :: Mark -> Event -> Transaction RW Ref
say branch event = do
    it <- once branch event
    wakes <- Kushim.query (Kushim.links ".by" it <> ofKind ".woken")
    it <$ when (null wakes) (void (Kushim.extend branch (woken it)))

-- | Appends it, unless the same is there already, of the same time.
once :: Mark -> Event -> Transaction RW Ref
once branch event = alreadyOn event >>= maybe (Kushim.extend branch event) pure

alreadyOn :: Event -> Transaction mode (Maybe Ref)
alreadyOn event = fmap (.ref) . find ((== event) . (.event)) <$> Kushim.query (ofKind event.kind <> foldMap (uncurry Kushim.field) (Map.toList event.header))

-- | What a page has a use for: the requests, and what a session keeps, are for programs.
readable :: Where
readable = Where ("kind NOT IN (" <> Sql (Text.intercalate ", " ["'" <> kind <> "'" | kind <- hidden]) <> ")") []

hidden :: [Text]
hidden = [".request", ".session-saved", ".tool"]
