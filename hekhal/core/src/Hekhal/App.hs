-- | hk in a native window. What the window shows is a value of the configuration's, with the page that the window is at in it, and each layer of that floats over those below it.
module Hekhal.App (
    -- * Configuration
    Config,
    defaultHekhal,
    pages,
    startAt,
    writing,
    window,
    key,
    drying,
    followDesktop,

    -- * Pages
    Link,
    Page (..),
    World (..),
    Presence (..),
    whenever,
    whileAttended,
    follow,
    write,
    onto,
    runApp,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (Async, async)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception qualified as Exception
import Control.Monad (foldM, void, when)
import Data.Foldable (toList, traverse_)
import Data.Functor ((<&>))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (find, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe)
import Data.Monoid (Last (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, getCurrentTime)
import Data.Traversable (for, mapAccumM)
import Dub.Key (Key (..), Modifier)
import GHC.Generics (Generic)
import Hekhal.Internal.Body (filled)
import Hekhal.Internal.Body qualified as Body
import Hekhal.Internal.Heard (heardIn)
import Hekhal.Internal.Lanes (Column, Road)
import Hekhal.Internal.Lanes qualified as Lanes
import Hekhal.Internal.Layout.Document (Block (..), baseStyle, columnGap, lineHeight, moved, said, wordsIn)
import Hekhal.Internal.Layout.Paragraph qualified as Paragraph
import Hekhal.Internal.Look (Look (dries, fonts), dark, light)
import Hekhal.Internal.Native (Input, Leaf (..), Phase (..), Plane (..), Screen (..), Strip (..), Window)
import Hekhal.Internal.Native qualified as Native
import Hekhal.Internal.Place (Change, Did (..), changed, changing)
import Hekhal.Internal.Pointer (linkAt)
import Hekhal.Internal.Reading (Answer (..), Reading, Whole (..))
import Hekhal.Internal.Reading qualified as Reading
import Hekhal.Internal.Running hiding (altering)
import Hekhal.Internal.Running qualified as Running
import Hekhal.Internal.Shape (Fonts, loadFonts)
import Hekhal.Internal.State (View)
import Hekhal.Internal.State qualified as State
import Hekhal.Internal.Steps (Act (..), Cursor, Keeper (..), Kept (..), Link, Sight (..), Step (..), Steps (..))
import Hekhal.Internal.Steps qualified as Steps
import Hekhal.Keys (Chord, Keys (..), chord, showKeys)
import Hekhal.Scene (Caret (..), Frame (..), Item (..), Lead (..), Pane (..), Rectangle (..), Scene (..), inWindow)
import Hekhal.Widget (Here (..), Place, Row (..), Some (..), Widget (actions, shown), Words (Quiet, Words), action)
import System.IO.Error (ioeGetErrorString, isUserError)

-- | The pages by their addresses, the first of which a window is at, what a window shows, the names of what keys do, how long new text takes to dry, whether it is dark while the desktop is, and whether a new window begins with writing. Of two for the same, the later is used, and keys do the first of what is there to be done.
data Config = Config {addresses :: Link -> Last Page, home :: Last Link, shows :: Last Page, keys :: Map Keys [Text], wetness :: Last Double, follows, writes :: Bool}

instance Semigroup Config where
    one <> other = Config{addresses = one.addresses <> other.addresses, home = one.home <> other.home, shows = one.shows <> other.shows, keys = Map.unionWith (<>) one.keys other.keys, wetness = one.wetness <> other.wetness, follows = one.follows || other.follows, writes = one.writes || other.writes}

instance Monoid Config where
    mempty = Config{addresses = mempty, home = mempty, shows = mempty, keys = Map.empty, wetness = mempty, follows = False, writes = False}

-- | Where the cursor can go no further to the right, `l` goes into what it is on, or else over to the next branch of the log, and `h` back to the left. Time has three sizes: `<C-h>` goes back by a step and `<C-l>` on, `z` to before the last change of a text and `Z` to after the next, and `H` to before the window last went to another page and `L` to after it next does. `q` closes what floats. Enter sends what is typed, and folds and unfolds. `?` lists what can be done.
defaultHekhal :: Config
defaultHekhal = foldMap (`key` "open") ["l", "<Right>"] <> foldMap (`key` "right") ["l", "<Right>"] <> foldMap (`key` "left") ["h", "<Left>"] <> mconcat [key keys called | (keys, called) <- [("<C-h>", "back"), ("<C-l>", "forward"), ("z", "undo"), ("Z", "redo"), ("H", "last page"), ("L", "next page")]] <> key "q" "close" <> key "<Esc>" "close" <> foldMap (key "<CR>") ["send", "unfold"] <> key "?" "list" <> window bare

pages :: (Link -> Maybe Page) -> Config
pages addresses = mempty{addresses = Last . addresses}

startAt :: Link -> Config
startAt link = mempty{home = pure link}

-- | In a new window the first keys type in the text that there is to type in.
writing :: Config
writing = mempty{writes = True}

-- | What each window shows, with 'Here' in it. It has a state of its own in each.
window :: Page -> Config
window page = mempty{shows = pure page}

-- | Keys do what has this name, of what can be done with the thing that the cursor is on, or else with what that is in. The cursor's own keys come first.
key :: Keys -> Text -> Config
key keys called = mempty{keys = Map.singleton keys [called]}

-- | How many seconds what is new in a text shines, as wet ink does. It can be read at once.
drying :: Double -> Config
drying seconds = mempty{wetness = pure seconds}

-- | It is dark while the desktop is, where it is always light otherwise.
followDesktop :: Config
followDesktop = mempty{follows = True}

-- | Nothing but the page that the window is at.
bare :: Page
bare = Page{start = Bare, world = mempty}

data Bare = Bare
    deriving (Eq, Generic)

instance Widget (Place Bare) where
    shown _ = Some Here

-- | Where a window goes: to a page, over to another branch, or so far back or on in time.
data Going = Staying | Towards Link | Over Road | Backward Steps.Reach | Forward Steps.Reach

-- | Goes to a page. The desktop opens an address that is no page's.
follow :: Link -> Change
follow link = changing (const (Towards link))

-- | What can be done wherever a window is.
everywhere :: Map Text Change
everywhere = foldMap (\(called, going) -> action called [changing (const going)]) [("back", Backward Steps.toLast), ("forward", Forward Steps.toNext), ("undo", Backward Steps.untilBefore), ("redo", Forward Steps.untilAfter), ("last page", Backward Steps.beforePage), ("next page", Forward Steps.afterPage)]

-- | Where the cursor goes when what a key does is done.
data Aim
    = Stay
    | Write
    | Onto Text
    | As [Maybe Cursor]
    | -- | Where it was on the branch before, which has the same down to the entry of a name.
      From Text Reading

-- | Has the next keys type in the text that there is to type in.
write :: Change
write = changing (const Write)

-- | Puts the cursor on the thing of a name, on the page that the window is at then, as soon as that has one.
onto :: Text -> Change
onto called = changing (const (Onto called))

-- | Whether what can be done is listed, and what was chosen of it.
data Listing = Unlisted | Listed | Chosen Text

-- | A name of something that can be done, and the keys for it.
data Choice = Choice {called, chords :: Text}
    deriving (Eq)

instance Widget Choice where
    shown choice = Some (Row (Words choice.called, Quiet (Words choice.chords)))
    actions choice = action "choose" [changing \_ -> Chosen choice.called]

newtype Choices = Choices [Choice]
    deriving (Eq)

-- | The page that a window is at, or the how many-th that it is only passing, and those beside it.
data Whereabouts = Whereabouts {at :: Link, passing :: Maybe Int, near :: Set Link}

presenceAt :: Link -> Whereabouts -> Presence
presenceAt link place
    | isJust place.passing = Away
    | link == place.at = Present
    | Set.member link place.near = Nearby
    | otherwise = Away

-- | Another branch of the page's log, in a column so many to the right of that, by a number that no other had.
data Beside = Beside {number, steps :: Int, road :: Road, branch :: Reading, foot :: Maybe Double}

instance Widget Choices where
    shown (Choices choices) = Some choices
    actions _ = action "close" [changing (const Unlisted)]

data Model = Model
    { theme :: Look
    , config :: Config
    , fonts :: Fonts
    , native :: Window
    , send :: Event -> IO ()
    , keeper :: Keeper
    , around :: Running
    -- ^ What the window shows.
    , visited :: Map Link Running
    -- ^ Those that it has been at since hk was started.
    , views :: Map Link View
    -- ^ What people had changed of the others.
    , since :: UTCTime
    -- ^ When that was so.
    , worlds :: [Async ()]
    , place :: TVar Whereabouts
    , passings :: Int
    , history :: Steps
    , unkept :: [Act]
    -- ^ The latest first.
    , isWaiting, hasChanged :: Bool
    , waited :: Int
    -- ^ Whether what is new is about to be kept, whether a page has changed meanwhile, and for how many seconds one has.
    , written :: Maybe (Async ())
    , stop :: Stop
    , count :: Int
    -- ^ Of the layers there have been.
    , extent :: (Double, Double)
    , begun :: [Chord]
    -- ^ The keys typed that start a binding but aren't one yet.
    , choices :: [Choice]
    -- ^ What can be done where the cursor is, while that is asked for.
    , aim :: Aim
    , did :: [(Link, Did)]
    -- ^ By what is typed or clicked now.
    , notice :: Maybe Text
    }

-- | The page that the window is at, the how many-th, the branches seen beside it, and what has it in step with the one before, until it is loaded.
data Stop = Stop {link :: Link, number :: Int, page :: Running, layers :: [Layer], besides :: [Beside], inStep :: Maybe (Reading -> Reading)}

-- | What is read of a layer, and where in the window it is and what it came from are, if it floats.
data Layer = Layer {number :: Int, reading :: Reading, floating :: Maybe (Rectangle, Rectangle)}

textSize, padding :: Double
textSize = 15
padding = columnGap textSize

runApp :: Keeper -> Look -> Config -> Window -> IO ()
runApp keeper plain config native = do
    let theme = maybe plain (\dries -> plain{dries}) (getLast config.wetness)
        home = fromMaybe "" (getLast config.home)
    fonts <- loadFonts theme.fonts
    latest <- newIORef Nothing
    let begin tell = do
            time <- getCurrentTime
            let history = maybe (Steps.begun Step{at = time, sight = Sight{page = home, stay = 0, cursors = [], listed = False}, edits = [], asks = []}) (.steps) keeper.kept
                views = foldMap (.views) keeper.kept
                since = maybe time (.since) keeper.kept
            around <- running (Map.findWithDefault Map.empty "" views) (fromMaybe bare (getLast config.shows))
            world <- async (living (tell . Happened "") (pure Present) since around)
            place <- newTVarIO Whereabouts{at = home, passing = Nothing, near = Set.empty}
            there <- seeing False history.here.sight Model{theme, config, fonts, native, send = tell, keeper, around, visited = Map.empty, views, since, worlds = [world], place, passings = 0, history, unkept = [Took history.here | null keeper.kept], isWaiting = False, hasChanged = False, waited = 0, written = Nothing, stop = Stop{link = "", number = -1, page = around, layers = [], besides = [], inStep = Nothing}, count = 0, extent = (0, 0), begun = [], choices = [], aim = Stay, did = [], notice = Nothing}
            -- a new window has the past of the last one, and begins at its first page all the same
            let isElsewhere = there.stop.link == "" || any (.isNew) keeper.kept
            begun <- refreshed there
            model <- if isElsewhere then entered home begun >>= refreshed . begunWriting >>= recorded else (if null keeper.kept then refreshed (begunWriting begun) else pure begun) >>= resting
            when (model.stop.link == "") (ioError (userError "There is no page to start at."))
            model <$ writeIORef latest (Just model)
        begunWriting model = if config.writes then model{aim = Write} else model
        next input model = do
            after <- update input model
            Just after <$ writeIORef latest (Just after)
    Native.run native begin next screenOf `Exception.finally` (readIORef latest >>= traverse_ \model -> Async.mapConcurrently_ Async.cancel model.worlds >> writeDown True model >>= traverse_ Async.wait . (.written))

-- * Time

-- | What a window shows, as it can be kept.
sightOf :: Model -> Sight
sightOf model = Sight{page = model.stop.link, stay = model.stop.number, cursors = map (Reading.cursorOf . (.reading)) model.stop.layers, listed = not (null model.choices)}

-- | After what somebody did. It is a step if it moved the cursor or changed anything.
recorded :: Model -> IO Model
recorded model
    | null edits, null asks, Steps.isLike sight model.history.here.sight = pure (overlooked model)
    | otherwise = do
        at <- getCurrentTime
        let step = Step{at, sight, edits, asks}
        resting model{history = Steps.stepped step model.history, unkept = Took step : model.unkept, did = []}
  where
    sight = sightOf model
    edits = [(link, edit) | (link, did) <- model.did, edit <- did.edits]
    asks = [(link, path) | (link, did) <- model.did, path <- did.asks]

-- | What a window shows by itself goes with the step that it is at, unless it is yet to be as that says.
overlooked :: Model -> Model
overlooked model = case model.aim of
    As _ -> model
    _ -> let history = model.history in model{history = history{here = history.here{sight = sightOf model}}}

-- | Has what is new kept in a second.
resting :: Model -> IO Model
resting model
    | model.isWaiting = pure model
    | otherwise = model{isWaiting = True} <$ forkIO (threadDelay 1_000_000 >> model.send Resting)

-- | Has what is new kept, beside the window, and after what was new before.
writeDown :: Bool -> Model -> IO Model
writeDown isWhole model = do
    values <- traverse (fmap valueIn . now) (Map.insert "" model.around model.visited)
    written <- async do
        traverse_ Async.waitCatch model.written
        model.keeper.keep isWhole (reverse model.unkept) model.history.here.sight (`Map.lookup` values) `Exception.catch` (model.send . Happened "" . Failed)
    pure model{unkept = [], isWaiting = False, hasChanged = False, written = Just written}

-- | So many steps back in time if negative, or on.
went :: Int -> Model -> IO Model
went count model = case (count, if count < 0 then Steps.backward model.history else Steps.forward model.history) of
    (0, _) -> seeing True model.history.here.sight model
    (_, Nothing) -> went 0 model
    (_, Just history)
        | count < 0 -> let edits = reverse model.history.here.edits in foldM (altering State.back) (passing Back edits) edits >>= went (count + 1)
        | otherwise -> let edits = history.here.edits in foldM (altering State.redone) (passing On edits) edits >>= went (count - 1)
      where
        passing act' edits = model{history, unkept = [Keeping link edit.path | (link, edit) <- edits] <> (act' : model.unkept)}
  where
    altering :: (forall state. (State.State state) => State.Edit -> state -> state) -> Model -> (Link, State.Edit) -> IO Model
    altering how there (link, edit) = pageAt link there >>= maybe (pure there) (\(page, after) -> after <$ Running.altering (how edit) page)

-- | With as many steps known before this one as it takes to say how far back something is, or all there are.
remembering :: Steps.Reach -> Model -> IO Model
remembering reach model
    | isJust (reach model.history) = pure model
    | otherwise =
        model.keeper.older >>= \case
            [] -> pure model
            earlier -> let history = model.history in remembering reach model{history = history{past = history.past <> earlier}}

-- | With the window as it was then.
seeing :: Bool -> Sight -> Model -> IO Model
seeing isPassing sight model = do
    there <- if (sight.page, sight.stay) == (model.stop.link, model.stop.number) then pure model else maybe model{notice = Just ("there is no page " <> sight.page)} (sharing Reading.hungAround model) <$> arrived isPassing sight.stay sight.page model
    choices <- if sight.listed then refreshed there >>= choicesOf else pure []
    pure there{aim = As sight.cursors, choices, begun = []}

-- * Pages

-- | The state of a page, if there is one at the address.
pageAt :: Link -> Model -> IO (Maybe (Running, Model))
pageAt link model
    | link == "" = pure (Just (model.around, model))
    | Just page <- Map.lookup link model.visited = pure (Just (page, model))
    | otherwise = for (getLast (model.config.addresses link)) \page -> do
        there <- running (Map.findWithDefault Map.empty link model.views) page
        world <- async (living (model.send . Happened link) (presenceAt link <$> readTVar model.place) model.since there)
        pure (there, model{visited = Map.insert link there model.visited, worlds = world : model.worlds})

-- | At a page, as the how many-th, if there is one at the address.
arrived :: Bool -> Int -> Link -> Model -> IO (Maybe Model)
arrived isPassing number link model =
    pageAt link model >>= traverse \(page, after) -> do
        let there = if isPassing then Just model.passings else Nothing
        atomically (writeTVar model.place Whereabouts{at = link, passing = there, near = Set.empty})
        -- it stays once it has been there for a moment, so that a page that is only passed connects to nothing
        when isPassing (void (forkIO (threadDelay 200_000 >> atomically (modifyTVar' model.place \now' -> if (now'.at, now'.passing) == (link, there) then now'{passing = Nothing} else now'))))
        pure after{stop = Stop{link, number, page, layers = [], besides = [], inStep = Nothing}, passings = model.passings + 1}

-- | Goes to a page, which has the cursor where that last was there, and what it has in common with this one where that is. An address that is no page's is for the desktop.
entered :: Link -> Model -> IO Model
entered link model
    | link == model.stop.link = pure model
    | otherwise =
        arrived False (model.stop.number + 1) link model >>= \case
            Just there -> pure (sharing (if isJust before then Reading.hungAround else Reading.hungOn) model there){aim = maybe Stay (As . (.cursors)) before, begun = []}
            Nothing -> (\isOpen -> if isOpen then model else model{notice = Just ("nothing follows " <> link)}) <$> model.native.browse link
  where
    before = find ((== link) . (.page)) (map (.sight) (model.history.here : model.history.past))

-- | Goes over to another branch of the log.
crossed :: Road -> Model -> IO Model
crossed road model = maybe model (\there -> there{aim = maybe Stay (From road.from . (.reading)) (listToMaybe model.stop.layers), begun = []}) <$> arrived False (model.stop.number + 1) road.to model

-- | With what the new page has in common with the one before where that is there, once it is loaded.
sharing :: ([(Text, Double)] -> Reading -> Reading) -> Model -> Model -> Model
sharing hang before after = after{stop = let stop = after.stop in stop{inStep = hang <$> listToMaybe [entries | page <- take 1 before.stop.layers, let entries = Reading.entriesInSight page.reading, not (null entries)]}}

-- * What a window shows

-- | The layers of what the window shows, with the page that it is at.
layersIn :: Now -> Now -> [Whole]
layersIn around page = [Whole{body, changedBy = \change -> fromMaybe Reading.nothing (listToMaybe (drop index (layersIn (altered change around) (altered change page))))} | (index, body) <- zip [0 ..] (Body.layers (filled (someOf page) (Body.body (someOf around))))]

-- | With its states as they are by now.
refreshed :: Model -> IO Model
refreshed model = do
    wholes <- (<> [listing | not (null model.choices)]) <$> (layersIn <$> now model.around <*> now model.stop.page)
    let olds = zipWith (\layer whole -> layer{reading = Reading.showing whole (if isJust layer.floating && not (isNear layer) then roomy layer.reading else layer.reading)}) model.stop.layers wholes
        new = zipWith begun [model.count ..] (drop (length olds) (zip (isNothing (listToMaybe olds) : repeat False) wholes))
    alongside (steady (aimed (settled (withLayers (olds <> new) model{count = model.count + length new}))))
  where
    -- it has all the room there is before it has more in it, so that what the cursor is on stays in sight
    roomy = uncurry Reading.sized (roomFor model)
    begun number (isPage, whole) =
        let reading = Reading.showing whole (roomy (Reading.reading model.fonts textSize))
         in if isPage then Layer{number, reading, floating = Nothing} else Layer{number, reading = Reading.enterText reading, floating = Just (nowhere, nowhere)}
    listing = Whole{body = Body.body (Choices model.choices), changedBy = const listing}

-- | With those branches of the page's log beside it that there is room for, as their pages have them by now.
alongside :: Model -> IO Model
alongside model = do
    (there, besides) <- mapAccumM with model (foldMap Lanes.beside (forkColumn model))
    atomically (modifyTVar' model.place \place -> place{near = Set.fromList [one.road.to | Just one <- besides]})
    pure (settled there{stop = let stop = there.stop in stop{besides = catMaybes besides}})
  where
    with now' (steps, road) =
        pageAt road.to now' >>= \case
            Nothing -> pure (now', Nothing)
            Just (page, after) -> do
                whole <- listToMaybe <$> (layersIn <$> now model.around <*> now page)
                let old = find ((== road.to) . (.road.to)) model.stop.besides
                    one body = Beside{number = maybe after.count (.number) old, steps, road, branch = Reading.showing body (maybe (uncurry Reading.sized (roomFor model) (Reading.aside (Reading.reading model.fonts textSize))) (.branch) old), foot = Nothing}
                pure (after{count = after.count + 1}, one <$> whole)

withLayers :: [Layer] -> Model -> Model
withLayers layers model = model{stop = let stop = model.stop in stop{layers}}

-- | In step with the page before, once this one is loaded and the cursor is where it was to go.
steady :: Model -> Model
steady model = case (model.stop.layers, model.stop.inStep, model.aim) of
    (page : others, Just hang, aim)
        | not (Reading.isEmpty page.reading || isWaiting aim) ->
            let there = withLayers (page{reading = hang page.reading} : others) model in settled there{stop = let stop = there.stop in stop{inStep = Nothing}}
    _ -> model
  where
    isWaiting = \case As _ -> True; From _ _ -> True; _ -> False

-- | With the cursor where it is to go, once that is there.
aimed :: Model -> Model
aimed model = case model.aim of
    Stay -> model
    -- text is found where it is laid out, which takes a size
    Write | model.extent /= (0, 0), Just layer <- live model -> reread layer (Reading.enterText layer.reading) model{aim = Stay}
    Onto called | (layer, reading) : _ <- [(layer, reading) | layer <- reverse model.stop.layers, Just reading <- [Reading.onNamed called layer.reading]] -> reread layer reading model{aim = Stay}
    From name before | page : _ <- model.stop.layers, model.extent /= (0, 0), isJust (Reading.footNamed name page.reading) -> reread page (Reading.steppedOver name before page.reading) model{aim = Stay}
    As cursors -> case zipWith (\layer cursor -> maybe (Just layer) (\there -> (\reading -> layer{reading}) <$> Reading.withCursor there layer.reading) cursor) model.stop.layers (cursors <> repeat Nothing) of
        layers | Just there <- sequence layers -> settled (withLayers there model){aim = Stay}
        _ -> model
    _ -> model

-- | With a change made of whatever it is of.
made :: Change -> Model -> IO Model
made change model = do
    did <- traverse (make change) (Map.fromList [("", model.around), (model.stop.link, model.stop.page)])
    let there = model{did = model.did <> Map.toList did}
    after <- case changed change Staying of
        Staying -> pure there
        Towards link -> entered link there
        Over road -> crossed road there
        Backward reach -> remembering reach model >>= \known -> maybe (pure known) (\count -> went (negate count) known) (reach known.history)
        Forward reach -> maybe (pure model) (`went` model) (reach model.history)
    let aiming = after{aim = changed change after.aim}
    case changed change (if null after.choices then Unlisted else Listed) of
        Unlisted -> refreshed aiming{choices = []}
        Listed | null after.choices -> choicesOf aiming >>= \choices -> refreshed aiming{choices}
        Listed -> refreshed aiming
        Chosen called -> refreshed aiming{choices = []} >>= \closed -> possible closed >>= maybe (pure closed) (`made` closed) . act [called]

-- | What can be done where the cursor is, the innermost first, up to the window.
possible :: Model -> IO [Map Text Change]
possible model = ((foldMap (Reading.around . (.reading)) (live model) <> [can | let can = overFrom model, not (Map.null can)]) <>) <$> outsideOf model

-- | What can be done with the window.
outsideOf :: Model -> IO [Map Text Change]
outsideOf model = (\around -> map actions (Body.outside (Body.body (someOf around))) <> [everywhere]) <$> now model.around

-- | Over to the branches beside, from where the cursor is. Of those that a way leads to it is the one that the window was at last, or else the nearest.
overFrom :: Model -> Map Text Change
overFrom model = foldMap (\(called, those) -> foldMap (\road -> action called [changing (const (Over road))]) (lastOf those)) [("left", ways.left), ("right", ways.right)]
  where
    ways = maybe mempty (Reading.roads . (.reading)) (live model)
    lastOf those = listToMaybe [road | step <- model.history.past, road <- those, road.to == step.sight.page] <|> listToMaybe those

choicesOf :: Model -> IO [Choice]
choicesOf model = (\can -> [Choice{called, chords = Text.unwords [showKeys keys | (keys, names) <- Map.toList model.config.keys, called `elem` names]} | called <- nub (concatMap Map.keys can)]) <$> possible model

-- | The layer that has the cursor: the highest with something for it to be on.
live :: Model -> Maybe Layer
live model = listToMaybe (filter (Reading.isSomewhere . (.reading)) (reverse (filter (not . isNear) model.stop.layers)) <> model.stop.layers)

-- | Whether it floats by a text, and leaves the cursor in that.
isNear :: Layer -> Bool
isNear layer = isJust (Reading.near layer.reading)

-- | With a layer of the page that is seen read otherwise.
reread :: Layer -> Reading -> Model -> Model
reread layer reading model = settled (withLayers [if other.number == layer.number then layer{reading} else other | other <- model.stop.layers] model)

-- * Where the layers are

-- | Of a layer that isn't seen.
nowhere :: Rectangle
nowhere = Rectangle 0 0 0 0

isSeen :: Layer -> Bool
isSeen = maybe True ((/= nowhere) . fst) . (.floating)

-- | How wide and high what is in a layer that floats can be.
roomFor :: Model -> (Double, Double)
roomFor model = (max 0 (fst model.extent - 2 * padding - around), max 0 (snd model.extent - above - padding - around))
  where
    around = 2 * inset model

-- | The room above a page, where one still sees what was scrolled out of it.
above :: Double
above = padding

-- | Where in the window a layer's own corner is.
cornerOf :: Model -> Layer -> (Double, Double)
cornerOf model layer = case layer.floating of
    Just (place, _) -> (place.left + inset model, place.top + inset model)
    Nothing -> (padding, above)

-- | How far what is written on what floats is from its edge.
inset :: Model -> Double
inset model = lineHeight model.fonts (baseStyle textSize) / 2

-- | With every layer where it belongs, and as large as what it shows if there is room: beside one that floats, or over or under what the cursor is on in the page.
settled :: Model -> Model
settled model = case model.stop.layers of
    page : others -> let there = fitted page in besidesOf there (withLayers (foldl' (\placed layer -> placed <> [layer `placedOver` placed]) [there] others) model)
    [] -> model
  where
    (width, height) = model.extent
    fitted page = page{reading = fittedIn page.reading}
    fittedIn = Reading.sized (max 0 (width - 2 * padding)) (max 0 (height - above - padding)) . Reading.coveredBy above
    -- each leaves the page's branch where that has the last of what both share
    besidesOf page there = there{stop = let stop = there.stop in stop{besides = [let foot = Reading.footNamed one.road.from page.reading; branch = fittedIn one.branch in Beside{number = one.number, steps = one.steps, road = one.road, foot = foot <* Reading.footNamed one.road.from branch, branch = maybe id (Reading.footed one.road.from) foot branch} | one <- stop.besides]}}
    placedOver layer placed = case Reading.near layer.reading of
        Nothing | under : _ <- filter (not . isNear) (reverse placed) -> maybe byLine (beside . fst) under.floating (cursorOf model under) layer
        Just (text, (start, end), part)
            | typed : _ <- [under | under <- placed, Reading.typedIn under.reading == Just (text, end)]
            , Just byText <- Reading.placeAt start typed.reading -> case (part, last placed) of
                (Just number, _) -> let list = byLine (inWindowOf typed byText) layer in list{reading = Reading.onPart number list.reading}
                (_, list) | Just (place, _) <- list.floating, place /= nowhere, snd (sideOf place layer) >= 8 * textSize -> beside place (cursorOf model list) layer
                _ -> hidden
        _ -> hidden
      where
        hidden = layer{floating = Just (nowhere, nowhere)}
    -- in whole rows, for half of the next one to be seen, on the side with more room. Of what is high it goes by the first part, a third of the window
    byLine from layer =
        let line = min from.height (height / 3)
            (higher, lower) = (from.top - padding - above, height - from.top - line - 2 * padding)
            (wide, high) = Reading.extentWithin (max 0 (width - 2 * padding - around)) (around * fromIntegral (max 1 (floor ((max higher lower - around) / around)) :: Int)) layer.reading
            top = if higher >= lower then from.top - padding - high - around else from.top + line + padding
         in floatingAt (from.left - inset model) top wide high from layer
    -- by the part with the glass, and no lower than the other one if that is high enough
    beside place from layer =
        let (onRight, room) = sideOf place layer
            (wide, high) = Reading.extentWithin (max 0 (min (32 * textSize) room - around)) (max 0 (height - padding - place.top - around)) layer.reading
            left' = if onRight then place.left + place.width + padding else place.left - padding - wide - around
         in floatingAt left' (max place.top (min (place.top + place.height - high - around) (from.top - inset model))) wide high from layer
    -- to the right, or to the left if there is too little room and more there
    sideOf place layer =
        let (rightwards, leftwards) = (width - 2 * padding - place.left - place.width, place.left - 2 * padding)
            onRight = rightwards >= min leftwards (fst (Reading.extentWithin (32 * textSize - around) height layer.reading) + around)
         in (onRight, if onRight then rightwards else leftwards)
    floatingAt left' top wide high from layer =
        let place = Rectangle (max padding (min (width - padding - wide - around) left')) (max above top) (wide + around) (high + around)
         in layer{reading = Reading.sized wide high layer.reading, floating = Just (place, from)}
    around = 2 * inset model
    inWindowOf layer place = let (right, down) = cornerOf model layer in place{left = place.left + right, top = place.top + down}

-- | Where in the window what the cursor is on in a layer is, or else the layer's corner.
cursorOf :: Model -> Layer -> Rectangle
cursorOf model layer = case (\place -> place{left = place.left + right, top = place.top + down}) <$> (places <> toList (Reading.caretPlace layer.reading)) of
    [] -> Rectangle right down 0 0
    found ->
        let (left', top') = (minimum (map (.left) found), minimum (map (.top) found))
         in Rectangle left' top' (maximum [place.left + place.width | place <- found] - left') (maximum [place.top + place.height | place <- found] - top')
  where
    (right, down) = cornerOf model layer
    places = [inWindow pane place | pane <- Map.elems (Reading.scene layer.reading).panes, Glass glass <- Map.elems pane.items, place <- glass]

-- * What is done at the window

-- | What happens beside the window: a page has changed or failed, or what is new is to be kept.
data Event = Happened Link Told | Resting

update :: Either Event Input -> Model -> IO Model
update input model = case input of
    Left (Happened link (Changed paths)) -> (if link `elem` ["", model.stop.link] <> map (.road.to) model.stop.besides then refreshed else pure) model{hasChanged = True, unkept = [Keeping link path | path <- reverse paths] <> model.unkept} >>= resting . overlooked
    Left (Happened link (Linked name)) -> resting model{unkept = Became link name : model.unkept}
    Left (Happened _ (Failed why)) -> pure model{notice = Just (whyFailed why)}
    Left Resting
        | model.hasChanged -> writeDown (model.waited `elem` takeWhile (<= model.waited) (iterate (* 10) 10)) model >>= \after -> resting after{waited = model.waited + 1}
        | otherwise -> (\after -> after{waited = 0}) <$> writeDown True model
    Right input' -> do
        after <- handled input' model{did = []}
        if length after.unkept > length model.unkept then resting (overlooked after) else if isAct input' then recorded after else pure (overlooked after)
  where
    isAct = \case
        Native.Pressed phase _ _ -> phase /= Release
        Native.Typed _ -> True
        Native.Pasted _ -> True
        Native.Clicked _ _ -> True
        Native.Tapped _ _ -> True
        Native.Dragged _ _ -> True
        Native.Filled{} -> True
        _ -> False

handled :: Input -> Model -> IO Model
handled input model = case input of
    Native.Sized width height -> refreshed model{extent = (width, height)}
    Native.Dark isDark | model.config.follows -> pure model{theme = ((if isDark then dark else light) model.theme.fonts){dries = model.theme.dries}}
    Native.Pressed Release released modifiers -> pressed Release released modifiers model
    Native.Pressed phase pressed' modifiers -> pressed phase pressed' modifiers model{aim = Stay, notice = Nothing}
    Native.Typed text -> foldM (\now' character -> pressed Press (KChar character) [] now') model (Text.unpack text)
    -- it is typed where text is, or else goes to the text that there is to type
    Native.Pasted text | Just layer <- live model -> let reading = Reading.typeIn text (if Reading.typing layer.reading then layer.reading else Reading.enterText layer.reading) in made reading.made (reread layer reading model){notice = Nothing}
    Native.Wheel left' top' by | (_, layer : _) <- layersAt left' top', Just one <- besideAt layer left' top' -> handled (Native.Wheel (left' - fromIntegral one.steps * apartIn model) top' by) model
    Native.Wheel left' top' by | (_, layer : _) <- layersAt left' top' -> let (right, down) = cornerOf model layer in pure (reread layer ((if isNear layer then Reading.scrolledAlone else Reading.scrolledBy) (left' - right) (top' - down) by layer.reading) model)
    Native.Clicked left' top' | (_, layer : _) <- layersAt left' top', isNear layer -> pure model
    -- what is clicked beside the page is gone over to
    Native.Clicked left' top'
        | ([], layer : _) <- layersAt left' top'
        , Just one <- besideAt layer left' top' -> do
            after <- made (changing (const (Over one.road))) model{notice = Nothing, begun = [], aim = Stay}
            let across = maybe 0 (\column -> fromIntegral (column.place - placeOf model - one.steps) * column.apart) (forkColumn after)
            pure (maybe after (\page -> let (right, down) = cornerOf after page in reread page (Reading.clicked (left' + across - right) (top' - down) page.reading) after) (listToMaybe after.stop.layers))
    -- what floats over what is clicked is closed, if it can be
    Native.Clicked left' top' | (over, under@(_ : _)) <- layersAt left' top' -> do
        after <- made (mconcat [change | layer <- over, Just change <- [act ["close"] (Reading.around layer.reading)]]) model{notice = Nothing, begun = [], aim = Stay}
        pure case reverse after.stop.layers of
            layer : below | length below + 1 == length under -> let (right, down) = cornerOf after layer in reread layer (Reading.clicked (left' - right) (top' - down) layer.reading) after
            _ -> after
    Native.Tapped left' top' | Just lead <- linkAt (screenOf model).scene left' top' -> case lead of
        To link -> made (follow link) model
        Acts | Just layer <- live model -> doing (chord KEnter [] :| []) model >>= \act' -> maybe (pure model) (\reading -> made reading.made (reread layer reading model)) (Reading.acted act' layer.reading)
        Acts -> pure model
    Native.Filled left' top' text ->
        handled (Native.Clicked left' top') model >>= \there -> case live there of
            Just layer | Just reading <- Reading.filled text layer.reading -> made reading.made (reread layer reading there)
            _ -> pure there
    Native.Dragged left' top' | Just layer <- live model -> let (right, down) = cornerOf model layer in pure (reread layer (Reading.draggedTo (left' - right) (top' - down) layer.reading) model)
    _ -> pure model
  where
    besideAt layer left' top'
        | isNothing layer.floating = find (\one -> or [left' >= place.left && left' < place.left + place.width && top' >= place.top && top' < place.top + place.height | (_, pane) <- panesBeside model one, let place = pane.frame.place]) model.stop.besides
        | otherwise = Nothing
    -- from the highest
    layersAt left' top' = break (maybe True (holds . fst) . (.floating)) (reverse model.stop.layers)
      where
        holds place = left' >= place.left && left' < place.left + place.width && top' >= place.top && top' < place.top + place.height

whyFailed :: Exception.SomeException -> Text
whyFailed failure = Text.pack case Exception.fromException failure of
    Just told | isUserError told -> ioeGetErrorString told
    _ -> Exception.displayException failure

-- | A key is for the cursor, or else does what it is bound to.
pressed :: Phase -> Key -> [Modifier] -> Model -> IO Model
pressed phase key' modifiers model = case live model of
    Nothing -> pure model
    Just layer
        | isKey
        , first : others <- model.begun
        , chords <- first :| others <> [chord key' modifiers] -> case bound chords model of
            Begun -> pure model{begun = NonEmpty.toList chords}
            _ -> doing chords model >>= \act' -> maybe (pure model{begun = []}) (\reading -> made reading.made (reread layer reading model){begun = []}) (Reading.acted act' layer.reading)
    Just layer -> do
        act' <- doing (chord key' modifiers :| []) model
        let (reading, answer) = Reading.press act' phase key' modifiers layer.reading
            now' = reread layer reading model
        case answer of
            Taken -> made reading.made now'
            Copied text -> model.native.copy text >> made reading.made now'{notice = Just (Text.show (Text.length text) <> " characters copied")}
            Followed link -> made (follow link) now'
            Unused
                | not isKey || Reading.typing reading -> pure now'
                | (KChar 'i', []) <- (key', modifiers) -> pure (reread layer (Reading.enterText reading) now')
                | Begun <- bound (chord key' modifiers :| []) model -> pure now'{begun = [chord key' modifiers]}
                | otherwise -> pure now'
  where
    isKey =
        phase /= Release && case key' of
            KModifier _ -> False
            _ -> True

-- | What keys typed one after another are: bound to names, the start of keys that are, or nothing.
data Bound = Bound [Text] | Begun | Unbound

bound :: NonEmpty Chord -> Model -> Bound
bound chords model = case Map.lookup (Keys chords) model.config.keys of
    Just names -> Bound names
    Nothing -> case Map.lookupGT (Keys chords) model.config.keys of
        Just (Keys longer, _) | NonEmpty.toList chords == NonEmpty.take (NonEmpty.length chords) longer -> Begun
        _ -> Unbound

-- | What keys do to things, the innermost first, and to the window that they are in. While no text is typed, Enter also does what can be done with a thing where that is one thing only, and lists it where it is more.
doing :: NonEmpty Chord -> Model -> IO ([Map Text Change] -> Maybe Change)
doing chords model =
    outsideOf model <&> \outside -> \case
        can : _
            | chords == chord KEnter [] :| []
            , not (any (Reading.typing . (.reading)) (live model))
            , not (any (`Map.member` can) names) -> case Map.elems can of
                [only] -> Just only
                _ -> Just list
        things -> act names (things <> [overFrom model] <> outside <> [action "list" [list]])
  where
    list = changing (const Listed)
    names = case bound chords model of
        Bound found -> found
        _ -> []

-- | The first that can be done of what has these names.
act :: [Text] -> [Map Text Change] -> Maybe Change
act names things = listToMaybe [change | can <- things, Just change <- map (`Map.lookup` can) names]

-- * How it looks

-- | What an address says of its page: its last part.
nameOf :: Link -> Text
nameOf = Text.take 24 . Text.takeWhileEnd (`notElem` (":/" :: String))

screenOf :: Model -> Screen
screenOf model =
    Screen
        { look = model.theme
        , title = nameOf model.stop.link
        , scene = Scene{panes, caret = listToMaybe [scene | (layer, scene) <- scenes, isLive layer] >>= (.caret)}
        , leaf = Leaf{number = model.stop.number, plane, told = Map.fromList ([(number, Reading.timesChanged layer.reading) | (layer, scene) <- scenes, number <- Map.keys scene.panes, number `mod` 4 /= 0] <> [(number, Reading.timesChanged one.branch) | (one, those) <- asides, (number, _) <- those]), isLoaded = not (any (Reading.isEmpty . (.reading)) (take 1 model.stop.layers))}
        , typing = any (Reading.typing . (.reading)) (live model)
        , -- what is scrolled away and only seen under something isn't said
          heard = Map.mapWithKey (\number -> heardIn (Map.findWithDefault [] number units)) (Map.filterWithKey (\number _ -> number `mod` 4 /= 0 || number == noticePane) panes)
        }
  where
    panes = Map.unions (Map.fromList said' : Map.fromList (concatMap snd asides) : map ((.panes) . snd) scenes)
    units = Map.unions [Map.mapKeys (shelfOf layer +) (Reading.unitsIn layer.reading) | (layer, _) <- scenes]
    (width, _) = model.extent
    isLive layer = Just layer.number == ((.number) <$> live model)
    scenes = [(layer, sceneOfLayer model (isLive layer) layer) | layer <- model.stop.layers, isSeen layer]
    asides = [(one, panesBeside model one) | one <- model.stop.besides]
    plane = maybe (Plane "" Map.empty) (\column -> Plane{branch = column.lanes.here, strips = strips column}) (forkColumn model)
    strips column =
        let strip steps road = (road.to, Strip{left = fromIntegral (column.place + steps) * column.apart, foot = maybe (-1 / 0) (above +) (Reading.footNamed road.from =<< (.reading) <$> listToMaybe model.stop.layers), panes = Set.fromList [number | (one, those) <- asides, one.road.to == road.to, (number, _) <- those]})
         in Map.fromList ((column.lanes.here, Strip{left = fromIntegral column.place * column.apart, foot = 0, panes = Set.fromList [number | (layer, scene) <- scenes, isNothing layer.floating, number <- Map.keys scene.panes]}) : zipWith strip [1 ..] column.lanes.right <> zipWith strip [-1, -2 ..] column.lanes.left)
    -- what there is to say is over the first lines of the page, out of the top of the window
    said' = do
        text <- toList model.notice
        let lines' = wordsIn model.fonts (baseStyle textSize) Nothing (Words text)
            wide = min (maximum (map (Paragraph.naturalWidth model.fonts) lines')) (max 1 (width - 2 * padding - 2 * inset model))
            block = said model.fonts wide textSize lines'
            (across, high) = (wide + 2 * inset model, block.height + 2 * inset model)
        [(noticePane, Pane{frame = Frame{name = "notice", place = Rectangle padding above across high, scrolled = 0}, items = Map.fromList (zip [0 ..] (Floating (Rectangle 0 0 across high) (Just (Rectangle 0 (-above) across 0)) : map (moved (inset model) (inset model)) block.items))})]

-- | Panes are numbered from the lowest to the highest: those of the page, those of each layer over it from this one on, and the notice.
layerPanes, noticePane :: Int
layerPanes = 1000
noticePane = 2 ^ (30 :: Int)

-- | The column of the page's log, if that forks.
forkColumn :: Model -> Maybe Column
forkColumn model = Reading.forkColumn . (.reading) =<< listToMaybe model.stop.layers

placeOf :: Model -> Int
placeOf = maybe 0 (.place) . forkColumn

apartIn :: Model -> Double
apartIn = maybe 0 (.apart) . forkColumn

-- | What is seen of a branch beside the page's, under all of the page.
panesBeside :: Model -> Beside -> [(Int, Pane)]
panesBeside model one =
    [ (number - 8 * (one.number + 1), Pane{frame = Frame{name = Text.show one.number, place = Rectangle (left + padding + across) (top + above) width height, scrolled}, items})
    | Just foot <- [one.foot]
    , Just own <- [Reading.forkColumn one.branch]
    , let across = fromIntegral (placeOf model + one.steps - own.place) * own.apart
    , (number, Pane{frame = Frame{place = Rectangle left top width height, scrolled}, items}) <- Reading.besideFrom foot one.branch
    ]

-- | The number that a layer's panes are counted from.
shelfOf :: Layer -> Int
shelfOf layer = maybe 0 (const (layerPanes * (layer.number + 2))) layer.floating

-- | A layer where it is in the window. One without the cursor has only a shade where that was. The first pane of one that floats is what it is on.
sceneOfLayer :: Model -> Bool -> Layer -> Scene
sceneOfLayer model isLive layer = Scene{panes = Map.fromList (zipWith (\first (number, pane) -> (shelf + number, named (dressed first (shifted pane)))) (True : repeat False) (Map.toList shown'.panes)), caret = (\caret -> Caret (shelf + caret.pane) caret.item caret.character) <$> shown'.caret}
  where
    (right, down) = cornerOf model layer
    shelf = shelfOf layer
    -- as far as the window goes around it, so that a row that is half there says that there are more
    shown' = Reading.scene (Reading.drawnBeyond (maybe 0 (const (inset model)) layer.floating) layer.reading)
    named pane = Pane{frame = Frame{name = Text.show layer.number, place = pane.frame.place, scrolled = pane.frame.scrolled}, items = Map.mapMaybe glassy pane.items}
    glassy = \case
        Glass places -> case Reading.near layer.reading of
            Just (_, _, part) -> Glass places <$ part
            Nothing -> Just (if isLive then Glass places else Trace places)
        item -> Just item
    dressed first pane = case layer.floating of
        Just (Rectangle left' top' width height, from)
            | first ->
                let scrolled = pane.frame.scrolled
                    ground = Floating (Rectangle 0 scrolled width height) (Just from{left = from.left - left', top = from.top - top' + scrolled})
                 in Pane{frame = Frame{name = pane.frame.name, place = Rectangle left' top' width height, scrolled}, items = Map.insert minBound ground (Map.map (moved (pane.frame.place.left - left') (pane.frame.place.top - top')) pane.items)}
        _ -> pane
    shifted (Pane (Frame name' (Rectangle left' top' width height) scrolled) items) = Pane (Frame name' (Rectangle (left' + right) (top' + down) width height) scrolled) items
