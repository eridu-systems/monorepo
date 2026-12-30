-- | The page that asks what there is to ask, one thing at a time, while the rest of merkavah comes.
module Setup (settingUp) where

import Control.Concurrent.Async (concurrently_)
import Control.Concurrent.STM (atomically, check, retry)
import Control.Monad (forever)
import Data.Aeson (FromJSON, ToJSON)
import Data.Foldable (fold, toList)
import Data.List (intersperse)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Hekhal
import Hekhal.Internal.Place (unkept)
import Hekhal.Widget
import Merkavah.Setup
import Merkavah.Setup.Asking (Answer (..), Asking (..), Hidden (..), Option (..), Question (..), Refusal (..), answered)
import Merkavah.Setup.Fetching (Arrived, described, fetch)
import Merkavah.Setup.Program (Directories)

-- | Given what begins a conversation, and says where that is.
settingUp :: Directories -> IO Link -> Config
settingUp here begin = pages (\link -> if link == "merkavah" then Just page else Nothing) <> startAt "merkavah"
  where
    page =
        Page
            { start = Setup{answers = [], ticked = Nothing, line = "", secret = "", isSent = False, computer = Nothing, fetching = Coming Nothing, doing = Nothing, trouble = Nothing, begun = Nothing}
            , world = \there -> concurrently_ (fetchingRest there) (lookAt here >>= working begin there)
            }

data Setup = Setup
    { answers :: [Answer]
    , ticked :: Maybe [Text]
    -- ^ Once it isn't what was ticked at first.
    , line, secret :: Text
    -- ^ Two, as what a step has changed is kept as it is later too.
    , isSent :: Bool
    -- ^ Whether the secret is to be tried.
    , computer :: Maybe Computer
    , fetching :: Fetching
    , doing, trouble :: Maybe Text
    , begun :: Maybe Link
    }
    deriving (Eq, Generic, ToJSON, FromJSON)

-- | The rest of merkavah.
data Fetching = Coming (Maybe Arrived) | Stopped Text | There
    deriving (Eq, Generic, ToJSON, FromJSON)

-- | What is to be asked or done now, once it is known what the computer is like.
asking :: Setup -> Maybe (Asking Computer Plan)
asking setup = answered setup.answers . questions <$> setup.computer

fetchingRest :: World Setup -> IO ()
fetchingRest here = do
    fetch "rest" (\arrived -> here.change \page -> page.fetching $= Coming (Just arrived)) >>= \case
        Right () -> here.change \page -> page.fetching $= There
        Left why -> do
            here.change \page -> page.fetching $= Stopped why
            atomically (here.state >>= check . (== Coming Nothing) . (.fetching))
            fetchingRest here

-- | Does what there is to do whenever nothing is left to ask before it.
working :: IO Link -> World Setup -> Computer -> IO ()
working begin here computer = do
    here.change \page -> page.computer $= Just computer
    forever do
        atomically (here.state >>= maybe retry pure . next) >>= id
        here.change \page -> (page.doing $= Nothing) <> (page.isSent $= False)
  where
    next setup
        | isJust setup.begun = Nothing
        | otherwise =
            asking setup >>= \case
                Do what act -> Just (says what >> act >>= changed)
                Hide _ Hidden{doing, try} | setup.isSent -> Just (says doing >> try setup.secret >>= either refused (\change -> changed change >> forgotten))
                Answered plan
                    | isNothing setup.trouble
                    , There <- setup.fetching
                    , Just known <- setup.computer ->
                        Just (carryOut known plan >>= either troubled (const (begin >>= \link -> here.change \page -> page.begun $= Just link)))
                _ -> Nothing
    says what = here.change \page -> page.doing $= Just what
    changed change = here.change \page -> page.computer $~ fmap change
    troubled why = here.change \page -> page.trouble $= Just why
    -- a step would have the secret as what was there before
    forgotten = here.change \page -> unkept (page.secret $= "")
    refused = \case
        Wrong why -> troubled why >> forgotten
        Unanswered why -> troubled why

instance Widget (Place Setup) where
    shown page = Some (Column (Share 9 (Row (Share 1 nothing, Share 4 (sheet page), Share 1 nothing)), Share 1 (Row (Share 1 nothing, Share 4 (progress page), Share 1 nothing))))
      where
        nothing = [] :: [Words]

    -- wherever the cursor is, Enter does the usual
    actions page = case (now page.begun, asking (now page)) of
        (Just link, _) -> action "send" [follow link, write]
        (_, Just (Choose _ ((option, _) : _))) -> action "send" (answer page (One option.called))
        (_, Just (Tick _ options _)) -> action "send" (goOn page options)
        _ -> mempty

-- | How far the rest is, on each page until it is there.
progress :: Place Setup -> Some
progress page = case now page.fetching of
    -- the cursor would begin there
    _ | isNothing (now page.computer) -> Some ([] :: [Words])
    There -> Some ([] :: [Words])
    Coming arrived -> Some (Quiet (Words ("Merkavah itself is on its way" <> foldMap ((": " <>) . described) arrived)))
    Stopped why -> Some (List [Some (Words ("The download has stopped. " <> why)), button "Go on with it" [asked (page.fetching $= Coming Nothing)]])

sheet :: Place Setup -> Some
sheet page = case (now page.begun, asking (now page)) of
    (Just link, _) -> ending "All is there" "Your agent works with you in the directory where you ran the command. In a terminal, merkavah begins a new conversation in the directory where you are. When you close the window, the agent stops.\n\nEnter sends what you write. Esc stops writing, so that you can move around, and i begins again. ? lists what else there is." [Some (Begin link)]
    (_, Just (Answered _))
        | Just why <- now page.trouble -> ending "That didn't work" why [button "Try again" [asked (page.trouble $= Nothing)]]
        | otherwise -> titled "That was all" "It goes on by itself as soon as merkavah is here." (back page)
    (_, Just (Choose question options)) -> asks question (Some [Choice number option page | (number, (option, _)) <- zip [1 ..] options]) "↑ and ↓ move, Enter chooses"
    (_, Just (Tick question options _)) ->
        firstly . drop 1 $
            parts question.asks question.about $
                [ Some [Ticked number option (option.called `elem` ticks page options) (toggled option.called) | (number, (option, _)) <- zip [1 ..] options]
                , Some (Quiet (Words "\n↑ and ↓ move, Enter ticks\n"))
                , button "Go on" (goOn page options)
                ]
      where
        toggled provider = [page.ticked $= Just (if provider `elem` ticks page options then filter (/= provider) (ticks page options) else ticks page options <> [provider])]
    (_, Just (Write question usual _)) -> asks question (Some (Field page)) (if Text.null usual then "Enter goes on" else "Enter alone takes " <> usual)
    (_, Just (Hide question secret)) -> asks question (Some (Field page)) (fromMaybe ("Ctrl+V pastes, Enter goes on" <> foldMap (", and alone takes " <>) secret.usual) (now page.doing))
    (_, Just (Leave why)) -> titled why "You can close this window. The command merkavah begins again." (back page)
    (_, Just _) -> titled (fold (now page.doing)) "" []
    -- empty, as the cursor would stay on what is there already
    _ -> firstly []
  where
    -- a log has the cursor at its end
    firstly :: [Some] -> Some
    firstly entries = Some (Column (Share 2 (Log mempty mempty entries), Share 1 ([] :: [Words])))
    titled title about end = Some (List (parts title about end))
    -- with the cursor on the button, however long the text is
    ending title about end = firstly (drop 1 (parts title about end))
    parts title about end = Some (Words "\n") : Some (Bold (Words (title <> "\n"))) : [Some (lined (about <> "\n")) | about /= ""] <> end
    asks question answering hint =
        titled question.asks question.about $
            [Some (Link url (Words url) <> Words "\n") | url <- toList question.link]
                <> [answering]
                <> [Some (lined ("\n" <> why)) | why <- toList (now page.trouble)]
                <> [Some (Quiet (Words ("\n" <> hint <> "\n")))]
                <> back page

-- | Lines that are set in are code.
lined :: Text -> Words
lined = mconcat . intersperse (Words "\n") . map (\text -> maybe (Words text) (Code . Words) (Text.stripPrefix "  " text)) . Text.splitOn "\n"

ticks :: Place Setup -> [(Option, Bool)] -> [Text]
ticks page options = fromMaybe [option.called | (option, True) <- options] (now page.ticked)

-- | With what is ticked, or to the first that could be.
goOn :: Place Setup -> [(Option, Bool)] -> [Change]
goOn page options = case ticks page options of
    [] -> [onto "1"]
    wanted -> answer page (Several wanted)

back :: Place Setup -> [Some]
back page = [button "Back" (towards page (take (length answers - 1) answers)) | not (null answers), isNothing (now page.doing)]
  where
    answers = now page.answers

-- | In a line of its own, as only what stands in one can be clicked.
button :: Text -> [Change] -> Some
button label changes = Some (Flow [Button label changes])

answer :: Place Setup -> Answer -> [Change]
answer page given = towards page (now page.answers <> [given])

-- | To what comes after these answers, with the cursor where that is answered.
towards :: Place Setup -> [Answer] -> [Change]
towards page answers = [page.answers $= answers, page.line $= "", page.trouble $= Nothing, aim]
  where
    aim = case answered answers . questions <$> now page.computer of
        Just (Choose _ _) -> onto "1"
        Just (Write _ _ _) -> write
        Just (Hide _ _) -> write
        Just (Tick _ _ _) -> mempty
        _ -> onto "begin"

data Choice = Choice Int Option (Place Setup)
    deriving (Eq)

instance Widget Choice where
    shown (Choice _ option page) = Some (Row (Share 2 (Button option.called (answer page (One option.called))), Share 5 (Quiet (Words option.about))))
    actions (Choice _ option page) = action "send" (answer page (One option.called))
    name (Choice number _ _) = Just (Text.show number)

-- | One of several that can be ticked, with what changes that.
data Ticked = Ticked Int Option Bool [Change]

instance Eq Ticked where
    Ticked number option on _ == Ticked number' option' on' _ = (number, option, on) == (number', option', on')

instance Widget Ticked where
    shown (Ticked _ option on toggled) = Some (Row (Share 2 (Button ((if on then "☑ " else "☐ ") <> option.called) toggled), Share 5 (Quiet (Words option.about))))
    actions (Ticked _ _ _ toggled) = action "send" toggled
    name (Ticked number _ _ _) = Just (Text.show number)

newtype Begin = Begin Link
    deriving (Eq)

instance Widget Begin where
    shown (Begin link) = button "Begin" [follow link, write]
    name _ = Just "begin"

-- | Where a line or a secret is typed.
newtype Field = Field (Place Setup)
    deriving (Eq)

instance Widget Field where
    shown (Field page) = Some case asking (now page) of
        Just (Hide _ _) -> Secret page.secret
        _ -> Editable page.line
    actions (Field page) = case asking (now page) of
        Just (Write _ usual _) | given <- Text.strip (now page.line), given' <- if Text.null given then usual else given, not (Text.null given') -> action "send" (answer page (One given'))
        Just (Hide _ secret) | isJust secret.usual || not (Text.null (Text.strip (now page.secret))) -> action "send" [asked (page.isSent $= True), page.trouble $= Nothing, onto "begin"]
        _ -> mempty
