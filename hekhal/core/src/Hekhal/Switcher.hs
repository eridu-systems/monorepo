-- | The addresses that a program begins at, each on keys of its own and in a list that floats over whatever page the window is at.
module Hekhal.Switcher (
    switching,
) where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Hekhal.App
import Hekhal.Keys (Keys)
import Hekhal.Widget

-- | `<Spc><Spc>` opens the list, whose rows go there.
switching :: [(Keys, Link)] -> Config
switching links = window Page{start = Switcher{links = map snd links, isOpen = False}, world = mempty} <> key "<Spc><Spc>" "switch" <> foldMap (uncurry key) links

data Switcher = Switcher {links :: [Link], isOpen :: Bool}
    deriving (Eq, Generic, ToJSON, FromJSON)

instance Widget (Place Switcher) where
    shown switcher = Some (Stack (Some Here : [Some (Links switcher) | now switcher.isOpen]))
    actions switcher = action "switch" [switcher.isOpen $~ not] <> foldMap (\link -> action link [follow link]) (now switcher.links)

newtype Links = Links (Place Switcher)
    deriving (Eq)

instance Widget Links where
    shown (Links switcher) = Some [Choice link switcher.isOpen | link <- now switcher.links]
    actions (Links switcher) = action "close" [switcher.isOpen $= False]

data Choice = Choice Link (Place Bool)
    deriving (Eq)

instance Widget Choice where
    shown (Choice link _) = Some (Words link)
    actions (Choice link isOpen) = action "open" [isOpen $= False, follow link]
