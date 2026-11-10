{-# LANGUAGE OverloadedStrings #-}
module Tox.Sync.StoreSpec (spec) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (foldl', sortOn)
import qualified Data.Set              as Set
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Sync.Event
import           Tox.Sync.Id
import           Tox.Sync.Store

author :: PublicKey
author = PublicKey (BS.replicate 32 0xaa)

graph :: GraphId
graph = chatGraph (GroupChat (BS.replicate 32 0x33))

-- | The home writes these messages one after another.
written :: Int -> [BS.ByteString]
written n = reverse (snd (foldl' write (emptyStore, []) [1 .. n]))
  where
    write (s, acc) i =
      let (_, bytes, s') = create graph author (fromIntegral i) (message i) s in (s', bytes : acc)
    message i = Received Nothing "Bob" (BS8.pack (show i)) Normal

-- | Put the events in the order of these keys. History pages arrive newest
-- first, so events can arrive before their parents.
shuffled :: [Int] -> [a] -> [a]
shuffled keys xs = map snd (sortOn fst (zip (zip (keys ++ repeat maxBound) [0 :: Int ..]) xs))

spec :: Spec
spec = describe "an event store" $ do
  it "counts its events and their bytes" $
    property $ \(Small n) ->
      let bytes = written (n `mod` 40)
          store = foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
      in (storedCount store, storedByteCount store) `shouldBe` (length bytes, sum (map BS.length bytes))

  it "knows its gaps and lowest rank as events come in any order" $
    property $ \(Small n) keys ->
      let store = foldl' (\s b -> either (const s) snd (insert b s)) emptyStore (shuffled keys (written (n `mod` 40)))
          events = eventsIn' store
          gaps = Set.fromList [i | (i, e) <- events, not (all (`member` store) (eventParents e))]
      in ( Set.fromList (map fst (frontier graph store))
         , missing graph store
         , lowestRank graph store )
         `shouldBe`
         ( gaps
         , Set.fromList [p | (_, e) <- events, p <- eventParents e, not (member p store)]
         , if null events then Nothing else Just (minimum (map (eventRank . snd) events)) )
  where eventsIn' = byRank graph
