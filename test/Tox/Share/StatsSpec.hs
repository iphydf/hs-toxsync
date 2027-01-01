{-# LANGUAGE OverloadedStrings #-}
module Tox.Share.StatsSpec (spec) where

import           Control.Exception  (evaluate)
import           Test.Hspec

import           Tox.Share.Closures (closures)
import           Tox.Share.Stats

spec :: Spec
spec =
  -- This must also work if nobody asks for the rate.
  it "only keeps the last second" $ do
    tally <- evaluate (foldl (\t n -> tick (n / 100) (sent (n / 100) "file" 1000 t)) empty [1 .. 10000])
    closures 10000 tally >>= (`shouldSatisfy` (< 1000))
    stats 100 "file" tally `shouldBe` Stats { rateUp = 100000, rateDown = 0, totalUp = 10000000, totalDown = 0 }
    ended <- evaluate (tick 102 tally)
    closures 1000 ended >>= (`shouldSatisfy` (< 30))
