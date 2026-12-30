-- | Questions one after the other, as data: a terminal and a window ask them each in its way.
module Merkavah.Setup.Asking (Asking (..), Answer (..), Question (..), Option (..), Hidden (..), Refusal (..), choose, tick, write, answered) where

import Control.Monad (ap)
import Data.Aeson (FromJSON, ToJSON)
import Data.List (find)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | What is known of the world goes in from outside, and comes out changed where something is tried: then all is asked anew, and what was answered before is given again by 'answered'.
data Asking world a
    = Answered a
    | Choose Question [(Option, Asking world a)]
    | -- | One or more of them, of which some are ticked already.
      Tick Question [(Option, Bool)] ([Text] -> Asking world a)
    | -- | A line, for which an empty one stands for the usual, if there is one.
      Write Question Text (Text -> Asking world a)
    | Hide Question (Hidden world)
    | -- | Says what it does.
      Do Text (IO (world -> world))
    | -- | It isn't to go on, for this reason.
      Leave Text
    deriving (Functor)

instance Applicative (Asking world) where
    pure = Answered
    (<*>) = ap

instance Monad (Asking world) where
    asking >>= next = case asking of
        Answered answer -> next answer
        Choose question options -> Choose question [(option, after >>= next) | (option, after) <- options]
        Tick question options after -> Tick question options (\ticked -> after ticked >>= next)
        Write question usual after -> Write question usual (\line -> after line >>= next)
        Hide question secret -> Hide question secret
        Do what act -> Do what act
        Leave why -> Leave why

data Answer = One Text | Several [Text]
    deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | What is asked, what one has to know for it, and where on the web to get what it wants.
data Question = Question {asks, about :: Text, link :: Maybe Text}
    deriving (Eq, Show)

data Option = Option {called, about :: Text}
    deriving (Eq, Show)

-- | It is tried at once, and is in no answer. An empty one stands for what is said here, if anything is.
data Hidden world = Hidden {usual :: Maybe Text, doing :: Text, try :: Text -> IO (Either Refusal (world -> world))}

data Refusal
    = -- | It has to be another one.
      Wrong Text
    | -- | The same one may do later.
      Unanswered Text
    deriving (Eq, Show)

-- | The first option is the usual one.
choose :: Question -> [(Option, a)] -> Asking world a
choose question options = Choose question [(option, Answered answer) | (option, answer) <- options]

tick :: Question -> [(Option, Bool)] -> Asking world [Text]
tick question options = Tick question options Answered

write :: Question -> Text -> Asking world Text
write question usual = Write question usual Answered

-- | What is left to ask after these answers, the first first: the names of options, and lines.
answered :: [Answer] -> Asking world a -> Asking world a
answered answers asking = case (answers, asking) of
    (One answer : others, Choose _ options) | Just (_, after) <- find ((== answer) . (.called) . fst) options -> answered others after
    (Several ticked : others, Tick _ _ after) -> answered others (after ticked)
    (One answer : others, Write _ _ after) -> answered others (after answer)
    _ -> asking
