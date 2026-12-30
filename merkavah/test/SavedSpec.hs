{-# LANGUAGE TemplateHaskell #-}

-- | What a session binds is kept only if it can be serialised.
module SavedSpec (tests) where

import Codec.Serialise (Serialise)
import Control.Monad (filterM)
import Data.Aeson (ToJSON)
import Data.List (isPrefixOf)
import Kushim ()
import Language.Haskell.TH
import Merkavah ()
import Merkavah.Alarm ()
import Merkavah.Channel ()
import Merkavah.Discord ()
import Merkavah.Event ()
import Merkavah.Feed ()
import Merkavah.Inference ()
import Merkavah.Replumb.Kept ()
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests = testCase "every type of Merkavah's and Kushim's that has a JSON form can be saved by a session" ((ofOurs > 10, unsaved) @?= (True, []))

ofOurs :: Int
unsaved :: [String]
(ofOurs, unsaved) =
    $( do
        instances <-
            reify ''ToJSON >>= \case
                ClassI _ found -> pure found
                _ -> pure []
        let ours = [name | InstanceD _ _ (AppT _ (ConT name)) _ <- instances, Just module_ <- [nameModule name], any (`isPrefixOf` module_) ["Merkavah", "Kushim"]]
        missing <- filterM (fmap not . isInstance ''Serialise . pure . ConT) ours
        let (count, names) = (length ours, map show missing)
        [|(count, names)|]
     )
