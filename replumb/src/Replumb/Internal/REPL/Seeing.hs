-- | What an input has bound stays what it means by the names, while others that run at once with it bind the same ones.
module Replumb.Internal.REPL.Seeing (Own, nothing, seeing) where

import Control.Monad qualified as Monad
import Control.Monad.Catch qualified as Catch
import GHC qualified
import GHC.Driver.Env.Types qualified as GHC (HscEnv (..))
import GHC.Runtime.Context qualified as GHC (InteractiveContext (..))
import GHC.Runtime.Eval.Types qualified as GHC (IcGlobalRdrEnv (..))
import GHC.Types.Name.Reader qualified as GHC (GlobalRdrElt, GlobalRdrEltX (..), GlobalRdrEnv, Parent (..), extendGlobalRdrEnv, globalRdrEnvElts, greName, mkGlobalRdrEnv, shadowNames)
import GHC.Types.Name.Set qualified as GHC (NameSet, elemNameSet, mkNameSet)
import Replumb.Internal.REPL.Imports qualified as Imports

-- | The names that an input has bound, without those that it has bound again since.
newtype Own = Own [GHC.GlobalRdrElt]

-- | Of an input that has run no item.
nothing :: Own
nothing = Own []

-- | Runs the action, a step of the input, in the scope with the input's own names before any others, and gives them with those that the action bound. The scope is left with the names that were bound last, whoever bound them.
seeing :: Own -> GHC.Ghc a -> GHC.Ghc (a, Own)
seeing (Own bound) action = do
    before <- prompt
    things <- GHC.mkNameSet . map GHC.getName . GHC.ic_tythings . GHC.hsc_IC <$> GHC.getSession
    let own = filter (isOneOf things) bound
        replaced = not (all ((`GHC.elemNameSet` namesOf before) . GHC.greName) own)
        leaving = Monad.when replaced . Imports.changingPrompt . const
    leaving (inFront own before)
    started <- namesOf <$> prompt
    result <- action `Catch.onException` leaving before
    after <- GHC.globalRdrEnvElts <$> prompt
    let made = filter ((not . (`GHC.elemNameSet` started)) . GHC.greName) after
        ours = GHC.mkNameSet (map GHC.greName (own <> made))
    leaving (inFront made before)
    pure (result, Own (filter ((`GHC.elemNameSet` ours) . GHC.greName) after))
  where
    prompt = GHC.igre_prompt_env . GHC.ic_gre_cache . GHC.hsc_IC <$> GHC.getSession

-- A name that was unscoped is no thing of the scope any more. Constructors, fields and methods go with their parent.
isOneOf :: GHC.NameSet -> GHC.GlobalRdrElt -> Bool
isOneOf things element = GHC.elemNameSet owner things
  where
    owner = case GHC.gre_par element of
        GHC.ParentIs parent -> parent
        GHC.NoParent -> GHC.greName element

namesOf :: GHC.GlobalRdrEnv -> GHC.NameSet
namesOf = GHC.mkNameSet . map GHC.greName . GHC.globalRdrEnvElts

inFront :: [GHC.GlobalRdrElt] -> GHC.GlobalRdrEnv -> GHC.GlobalRdrEnv
inFront elements environment = foldl' GHC.extendGlobalRdrEnv (GHC.shadowNames True environment (GHC.mkGlobalRdrEnv elements)) elements
