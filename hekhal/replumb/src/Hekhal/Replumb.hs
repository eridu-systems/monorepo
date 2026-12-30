-- | Haskell sessions as pages: what was run, the newest at the bottom, and under it a row for the next statement.
module Hekhal.Replumb (
    replumb,
    conversation,
) where

import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (atomically, retry)
import Control.Monad (forever)
import Data.Aeson (FromJSON, ToJSON)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Generics (Generic)
import Hekhal.App
import Hekhal.Clock (Clock (..), withMinutes)
import Hekhal.Internal.Terminal.Stream (Stream)
import Hekhal.Internal.Terminal.Stream qualified as Stream
import Hekhal.LogRow (logRow, shortened)
import Hekhal.Replumb.Completion (Completion)
import Hekhal.Replumb.Completion qualified as Completion
import Hekhal.Replumb.Shown (display)
import Hekhal.Replumb.Talk (Talk (..), knownSessions, ownIdentity, withSession)
import Hekhal.View (Span)
import Hekhal.Widget
import Replumb.Wire (Display, Ending (..), Reply (Completed, Described, Ended), Request (..))
import Replumb.Wire qualified as Wire
import System.Environment (lookupEnv)

-- | A session on this machine is at @session:here@, and one of another server at its name. @servers@ lists those that facetious knows, and says who the user is to them. Tab goes on with a statement, and Control and c stops one.
replumb :: Config
replumb =
    pages \case
        "servers" -> Just servers
        "session:here" -> Just (conversation (withSession Nothing))
        link -> conversation . withSession . Just <$> Text.stripPrefix "session:" link
        <> key "<Tab>" "complete"
        <> key "<S-Tab>" "complete backwards"
        <> key "<C-c>" "stop"

data Servers = Servers {names :: [Text], identity :: Text}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Servers) where
    shown servers' = Some (List (map Server (now servers'.names), Words ("Your identity is " <> now servers'.identity)))

newtype Server = Server Text
    deriving (Eq)

instance Widget Server where
    shown (Server host) = Some (Link ("session:" <> host) (Words host))
    actions (Server host) = action "open" [follow ("session:" <> host)]

servers :: Page
servers =
    Page
        { start = Servers{names = [], identity = ""}
        , world = \here -> whileAttended here \_ -> do
            names <- knownSessions
            identity <- ownIdentity
            here.change \page -> (page.names $= names) <> (page.identity $= identity)
        }

data Cell = Cell {number :: Int, author :: Text, at :: Maybe Clock, command :: Text, output :: [[Span]], outcome :: Maybe (Either Text (Maybe Display))}
    deriving (Eq, Generic, ToJSON, FromJSON)

data Session = Session
    { author, directory :: Text
    , cells :: Map Int Cell
    , draft :: Text
    , completion :: Maybe Completion
    , asking :: [Request]
    -- ^ What the session hasn't been asked yet.
    , minute :: Maybe Clock
    }
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Session) where
    shown page = Some (Stack (Some (Log mempty mempty ([CellOf page cell | cell <- Map.elems (each page.cells)], Writing page)) : foldMap (Completion.ways page.draft) (now page.completion)))
    actions page = foldMap (stop page . fst) (Map.lookupMax (Map.filter (isNothing . (.outcome)) (now page.cells)))

stop :: Place Session -> Int -> Map Text Change
stop page number = action "stop" [asked (page.asking $~ (<> [Stop number]))]

data CellOf = CellOf (Place Session) (Place Cell)

instance Eq CellOf where
    CellOf _ one == CellOf _ other = one == other

instance Widget CellOf where
    shown (CellOf _ cell) = logRow (Words (shortened (now cell.author))) (now cell.at) ([Some (Source cell.command)] <> [Some (Printed output) | let { output = now cell.output }, not (null output)] <> ended)
      where
        ended = case now cell.outcome of
            Nothing -> []
            Just (Left why) -> [Some (Words ("error: " <> why))]
            Just (Right shown') -> maybeToList (display =<< shown')
    actions (CellOf page cell) = if isNothing (now cell.outcome) then stop page (now cell.number) else mempty
    name (CellOf _ cell) = Just (Text.show (now cell.number))

newtype Writing = Writing (Place Session)
    deriving (Eq)

instance Widget Writing where
    shown (Writing page) = logRow "" Nothing (List (Quiet (Words (now page.directory)), Source page.draft))
    actions (Writing page) = action "send" sent <> action "complete" [byTyped (foldMap (completing 1))] <> action "complete backwards" [byTyped (foldMap (completing (-1)))]
      where
        command = now page.draft
        number = maybe 0 ((+ 1) . fst) (Map.lookupMax (now page.cells))
        sent
            | Text.null (Text.strip command) = []
            | otherwise = [asked ((page.cells $~ Map.insert number Cell{number, author = now page.author, at = now page.minute, command, output = [], outcome = Nothing}) <> (page.asking $~ (<> [Run number command]))), page.draft $= ""]
        completing step before
            | Just completion <- Completion.next step before =<< now page.completion = considering completion page
            | step > 0 = (page.completion $= Just (Completion.asking before (Text.drop (Text.length before) command))) <> (page.asking $~ (<> [Complete before]))
            | otherwise = mempty

-- | With another way to go on in the text, of which the session is asked what it is.
considering :: Completion -> Place Session -> Change
considering completion page =
    (page.draft $= Completion.text completion) <> case Completion.considered completion of
        Just way | way.isName -> (page.completion $= Just completion) <> (page.asking $~ (<> [Describe way.label]))
        _ -> page.completion $= Just (Completion.about Nothing completion)

-- | Has a session until that ends.
conversation :: ((Talk -> IO ()) -> IO ()) -> Page
conversation open =
    Page
        { start = Session{author = "me", directory = "~", cells = Map.empty, draft = "", completion = Nothing, asking = [], minute = Nothing}
        , world = \here -> withMinutes \clock -> do
            user <- lookupEnv "USER"
            -- what an earlier session hadn't finished never will be
            here.change \page -> (page.asking $= []) <> (page.cells $~ fmap \cell -> cell{outcome = Just (fromMaybe (Left "the session has ended") cell.outcome)}) <> foldMap ((page.author $=) . Text.pack) user
            open \talk ->
                race_ (whenever clock \minute -> here.change \page -> page.minute $= Just minute) $
                    race_ (forever (passedOn here talk)) $
                        race_ (whenever here.state \state -> for_ state.completion \completion -> if Completion.text completion == state.draft then pure () else here.change \page -> page.completion $= Nothing) $
                            answered here talk Map.empty
        }
  where
    passedOn :: World Session -> Talk -> IO ()
    passedOn here talk = do
        request <- atomically (here.state >>= \state -> case state.asking of [] -> retry; request : _ -> pure request)
        talk.ask request
        here.change \page -> page.asking $~ drop 1

answered :: World Session -> Talk -> Map Int Stream -> IO ()
answered here talk streams =
    atomically talk.answers >>= \case
        Nothing -> fail "the session has ended"
        Just reply -> case reply of
            Wire.Printed number said -> do
                let stream = Stream.write said (Map.findWithDefault Stream.empty number streams)
                changing number \cell -> cell{output = Stream.spans stream}
                answered here talk (Map.insert number stream streams)
            Ended number ending -> do
                changing number \cell -> cell{outcome = Just ending.result}
                here.change \page -> page.directory $= Text.pack ending.directory
                answered here talk (Map.delete number streams)
            Completed before found -> do
                here.change \page -> foldMap (`considering` page) (Completion.offered before found =<< now page.completion)
                answered here talk streams
            Described called about -> do
                here.change \page -> page.completion $~ fmap \completion -> if fmap (.label) (Completion.considered completion) == Just called then Completion.about about completion else completion
                answered here talk streams
  where
    changing number change = here.change \page -> page.cells $~ Map.adjust change number
