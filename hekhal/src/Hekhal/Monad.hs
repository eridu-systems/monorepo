-- | What the user's configuration and key bindings are written in: `HekhalM` actions, such as `bind Insert "<C-s>" (insert "[sh'|")`. The shell's own bindings are such calls too, run before the user's, so that a binding of the same keys in the same mode replaces one.
module Hekhal.Monad (
    HekhalM,
    Mode (..),
    bind,
    insert,
    addPage,
    openPage,
    post,
    openPrompt,
) where

import Data.Dynamic (Dynamic)
import Data.Text (Text)

import Hekhal.Internal.Monad (HekhalM, Request (..), request)
import Hekhal.Keys (Keys)
import Hekhal.Page (Page, PageName)
import Hekhal.Text (Mode (..))

-- | Binds the keys, in the mode, to the action. In normal mode, bound keys are looked at before the window's own, unless the window is half through a command (`f`, a count, `g`); in insert mode they are looked at before typing. The page the cursor is in may keep every key for itself, and the minibuffer has its own normal mode.
bind :: Mode -> Keys -> HekhalM () -> HekhalM ()
bind mode keys action = request (Bind mode keys action)

-- | Types the text in the window the cursor is in, as if its keys were pressed, but with no binding taking them.
insert :: Text -> HekhalM ()
insert = request . Type

-- | Puts the cursor in the page, by its name. A page that the shell wasn't given is said so.
openPage :: PageName -> HekhalM ()
openPage = request . Open

-- | Gives the shell a page, started now, that `openPage` and the keys can open. A page of the same name is replaced (and closed, if it is open), so the RC module's `main` can add its pages each time it runs.
addPage :: Page -> HekhalM ()
addPage = request . AddPage

-- | Gives every page the event, which each hears as `Posted`: how a binding talks to a page.
post :: Dynamic -> HekhalM ()
post = request . Post

-- | Opens the minibuffer, where statements are typed.
openPrompt :: HekhalM ()
openPrompt = request OpenPrompt
