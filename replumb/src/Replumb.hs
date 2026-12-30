{-# LANGUAGE Trustworthy #-}

-- | What code in the REPL uses of replumb, in one import. "Replumb.Git" is imported qualified: @import Replumb.Git qualified as Git@.
module Replumb (
    module Replumb.Async,
    module Replumb.Command,
    module Replumb.Files,
    module Replumb.Haskell,
    module Replumb.Match,
    module Replumb.Nix,
    module Replumb.Text,
    exit,
    scopeDepth,
) where

import Replumb.Async
import Replumb.Command
import Replumb.Files
import Replumb.Haskell
import Replumb.Match
import Replumb.Nix
import Replumb.Scope (exit, scopeDepth)
import Replumb.Text
