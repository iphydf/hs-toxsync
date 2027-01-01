{-# LANGUAGE OverloadedStrings #-}
module Tox.Sync.StoreSpec (spec) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (sortOn)
import qualified Data.List             as List
import qualified Data.Set              as Set
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Sync.Event
import           Tox.Sync.Histories    (at)
import           Tox.Sync.Id
import           Tox.Sync.Store

author :: PublicKey
author = PublicKey (BS.replicate 32 0xaa)

graph :: GraphId
graph = chatGraph (GroupChat (BS.replicate 32 0x33))

-- | Author @n@ sequential messages from the home.
written :: Int -> [BS.ByteString]
written n = reverse (snd (List.foldl' write (emptyStore, []) [1 .. n]))
  where
    write (s, acc) i =
      let (_, bytes, s') = create graph author (at i) (message i) s in (s', bytes : acc)
    message i = Received Nothing "Bob" (BS8.pack (show i)) Normal

-- | Reorder events according to the given sort keys. History pages arrive
-- newest first, so children can arrive before their parents.
shuffled :: [Int] -> [a] -> [a]
shuffled keys xs = map snd (sortOn fst (zip (zip (keys ++ repeat maxBound) [0 :: Int ..]) xs))

spec :: Spec
spec = describe "EventStore" $ do
  it "tracks total event count and encoded byte size" $
    property $ \(Small n) ->
      let bytes = written (n `mod` 40)
          store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
      in (storedCount store, storedByteCount store) `shouldBe` (length bytes, sum (map BS.length bytes))

  it "tracks gaps and lowest rank regardless of insertion order" $
    property $ \(Small n) keys ->
      let store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore (shuffled keys (written (n `mod` 40)))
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
