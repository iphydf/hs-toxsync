module Tox.Sync.ScaleSpec (spec) where

import           Control.Monad  (forM_, unless)
import           Test.Hspec

import           Tox.Sync.Scale

spec :: Spec
spec = describe "scale & behavioural invariants (Small tier)" $
  forM_ allScenarios $ \(name, fn) ->
    it name $ do
      res <- runScenario name fn Small
      unless (null (srViolations res)) $
        expectationFailure (unlines (srViolations res))
