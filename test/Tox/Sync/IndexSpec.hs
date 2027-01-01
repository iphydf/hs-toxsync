{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
module Tox.Sync.IndexSpec (spec) where

import qualified Data.ByteString    as BS
import           Data.List          (nub, sort)
import qualified Data.List          as List
import qualified Data.Map.Strict    as Map
import qualified Data.Set           as Set
import           Data.Word          (Word64)
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Sync.Event
import           Tox.Sync.Histories
import           Tox.Sync.Id
import qualified Tox.Sync.Index     as Index
import           Tox.Sync.Store

-- | Snapshot of observable state from both 'EventStore' and 'Index.Index':
-- global metadata, per-graph state, and per-event lookups.
data Answers = Answers
  [GraphId] [(GraphId, [EventId])] (Int, Int)
  [([EventId], [(EventId, Word64)], Set.Set EventId, Maybe Word64)]
  [(Bool, Maybe Word64, Maybe GraphId)]
  deriving (Eq, Show)

-- | Query the same observable state from both the store and the index.
observed :: [EventId] -> EventStore -> Index.Index -> (Answers, Answers)
observed ids store index = (fromStore, fromIndex)
  where
    fromStore = Answers
      (storeGraphs store) (allHeads store) (storedCount store, storedByteCount store)
      [ (headsOf g store, [(i, eventRank e) | (i, e) <- frontier g store], missing g store, lowestRank g store)
      | g <- graphIds ]
      [ (member i store, eventRank <$> lookupEvent i store, eventGraph <$> lookupEvent i store) | i <- ids ]
    fromIndex = Answers
      (Index.graphs index) (Index.allHeads index) (Index.indexedCount index, Index.indexedByteCount index)
      [ (Index.headsOf g index, Index.frontier g index, Index.missing g index, Index.lowestRank g index)
      | g <- graphIds ]
      [ (Index.member i index, Index.rankOf i index, Index.graphOf i index) | i <- ids ]

spec :: Spec
spec = describe "an event index" $ do
  it "matches the store after every event regardless of arrival order or duplicates" $
    checkCoverage $ mapSize (min 30) $ \steps keys twice ->
      let bytes = arriving keys twice (history steps)
          ids = nub (map eventIdOf bytes)
          final = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          arrived = Map.fromListWith min (zip ids' [0 :: Int ..]) where ids' = map eventIdOf bytes
          early = or [ any (\p -> Map.findWithDefault (-1) p arrived > Map.findWithDefault 0 i arrived) (eventParents e)
                     | i <- ids, Just e <- [lookupEvent i final] ]
          across = or [ any (\p -> maybe False ((/= eventGraph e) . eventGraph) (lookupEvent p final)) (eventParents e)
                      | i <- ids, Just e <- [lookupEvent i final] ]
          go _ _ [] = property True
          go store index (b : rest) =
            case (insert b store, Index.insert b index) of
              (Left e, Left e') -> e === e' .&&. go store index rest
              (Right (i, store'), Right (i', _, index')) ->
                let (s, x) = observed ids store' index'
                in i === i' .&&. s === x .&&. go store' index' rest
              (r, r') -> counterexample (show (fmap fst r, fmap (\(i, _, _) -> i) r')) False
      in cover 20 early "with children before parents"
       . cover 12 across "with parents in other graphs"
       . cover 12 (storedCount final < length ids) "with rejected events"
       . cover 35 (length bytes > length ids) "with duplicates"
       $ go emptyStore Index.emptyIndex bytes

  it "creates the same event as the store" $
    property $ \steps keys ->
      let bytes = arriving keys [] (history steps)
          store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          index = List.foldl' (\x b -> either (const x) (\(_, _, x') -> x') (Index.insert b x)) Index.emptyIndex bytes
      in conjoin
           [ (\(i, b, _) -> (i, b)) (create g alice (at (99 :: Int)) (Received Nothing "Al" "hi" Normal) store)
             === (\(i, b, _) -> (i, b)) (Index.create g alice (at (99 :: Int)) (Received Nothing "Al" "hi" Normal) index)
           | g <- graphIds ]

  it "returns the decoded event on first insert and Nothing for duplicates" $ do
    let bytes = history [Write 0 0, Write 0 0]
        index = List.foldl' (\x b -> either (const x) (\(_, _, x') -> x') (Index.insert b x)) Index.emptyIndex bytes
        first = BS.concat (take 1 bytes)
    fmap (\(_, e, _) -> e) (Index.insert first index) `shouldBe` Right Nothing
    fmap (\(_, e, _) -> fmap eventRank e) (Index.insert first Index.emptyIndex) `shouldBe` Right (Just 0)

  it "tracks missing parents at gaps identically to the store" $
    withMaxSuccess 50 $ mapSize (min 30) $ \steps keys twice ->
      let bytes = arriving keys twice (history steps)
          store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          index = List.foldl' (\x b -> either (const x) (\(_, _, x') -> x') (Index.insert b x)) Index.emptyIndex bytes
      in conjoin
           [ (Set.fromList (Index.lacking i index), Index.bare i index)
               === (Set.fromList [p | p <- eventParents e, not (member p store)], not (any (`member` store) (eventParents e)))
           | g <- graphIds, (i, e) <- frontier g store ]

  it "records newly inserted events in order since the last reset" $
    withMaxSuccess 50 $ mapSize (min 30) $ \steps keys twice (Small cut) ->
      let bytes = arriving keys twice (history steps)
          (early, late) = splitAt (cut `mod` (length bytes + 1)) bytes
          taking = List.foldl' (\x b -> either (const x) (\(_, _, x') -> x') (Index.insert b x))
          old = taking Index.emptyIndex early
          new = taking (Index.withoutAdded old) late
          fresh = List.foldl' (\(seen, acc) b -> let i = eventIdOf b in
                           if i `elem` seen || either (const True) (const False) (decodeEvent b) then (seen, acc) else (i : seen, acc ++ [b]))
                         (map (\(i, _, _) -> i) (Index.added old) ++ [i | b <- early, let i = eventIdOf b, Index.member i old], [])
                         late
      in map (\(_, _, b) -> b) (Index.added new) === filter (\b -> Index.member (eventIdOf b) new) (snd fresh)

  it "restores identical state from persisted rows in any order" $
    withMaxSuccess 50 $ mapSize (min 30) $ \steps keys twice order ->
      let bytes = arriving keys twice (history steps)
          ids = nub (map eventIdOf bytes)
          store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          index = List.foldl' (\x b -> either (const x) (\(_, _, x') -> x') (Index.insert b x)) Index.emptyIndex bytes
          events = [(i, e) | i <- ids, Just e <- [lookupEvent i store]]
          rows = [(i, eventGraph e, eventRank e, maybe 0 BS.length (eventBytes i store)) | (i, e) <- events]
          links = [(i, p) | (i, e) <- events, p <- eventParents e]
          shuffled :: [a] -> [a]
          shuffled = map snd . Map.toList . Map.fromList . zip (zip (order ++ repeat (0 :: Int)) [0 :: Int ..])
          -- Head order does not matter here because digests and new events sort them.
          answers x = [ show (sort (Index.graphs x), map (fmap sort) (Index.allHeads x), Index.indexedCount x, Index.indexedByteCount x) ]
            ++ concat [ [show (sort (Index.headsOf g x)), show (Index.frontier g x), show (Index.missing g x), show (Index.lowestRank g x)] | g <- graphIds ]
            ++ [ show (Index.member i x, Index.rankOf i x, Index.graphOf i x, Index.lacking i x, Index.bare i x) | i <- ids ]
      in answers index === answers (Index.restored (shuffled rows) (shuffled links))

