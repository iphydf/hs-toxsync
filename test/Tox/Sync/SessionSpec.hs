module Tox.Sync.SessionSpec (spec) where

import qualified Data.ByteString    as BS
import           Data.List          (foldl', nub)
import qualified Data.Map.Strict    as Map
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Sync.Event
import           Tox.Sync.Histories
import           Tox.Sync.Id
import           Tox.Sync.Protocol
import           Tox.Sync.Session
import           Tox.Sync.Store

-- | Build read rows out of every stored event.
everything :: EventStore -> Map.Map EventId Walked
everything store = Map.fromList
  [ (i, Walked (eventRank e) (eventGraph e) bytes [(p, eventRank pe) | p <- eventParents e, Just pe <- [lookupEvent p store]])
  | i <- concatMap (`idsIn` store) (storeGraphs store), Just e <- [lookupEvent i store], Just bytes <- [eventBytes i store] ]

-- | Answer a message with the rows of a read.
fromRead :: Map.Map EventId Walked -> SessionMessage -> Maybe [SessionMessage]
fromRead found message = answered <$> reading message
  where
    answered = \r -> case r of
      ReadEvents ids            -> eventsAnswer ids (Map.map walkedBytes found)
      ReadHistory g start limit -> historyAnswer g start limit found

spec :: Spec
spec = describe "a session's reads" $ do
  it "answer a Want as the store does" $
    property $ \steps keys picks absent ->
      let bytes = arriving keys [] (history steps)
          store = foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          ids = nub (map eventIdOf bytes)
          asked = [ids !! (p `mod` length ids) | not (null ids), p <- picks]
                  ++ [EventId (BS.replicate 32 a) | a <- absent]
      in fromRead (everything store) (Want asked) === Just (answer store (Want asked))

  it "answer a History as the store does, with any limit" $
    checkCoverage $ mapSize (min 50) $ \steps keys picks (Small g) (Small limit) ->
      let bytes = arriving keys [] (history steps)
          store = foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          ids = nub (map eventIdOf bytes)
          start = [ids !! (p `mod` length ids) | not (null ids), p <- picks]
          graph = graphIds !! (g `mod` length graphIds)
          walked = ancestors start (limit + 1) store
          message = History graph start (fromIntegral limit)
      in cover 20 (length walked > limit) "with the limit cutting the walk"
         $ fromRead (everything store) message === Just (answer store message)

  it "cuts a tie in rank where the store does" $ do
    -- Two devices write after the first event, and the first device merges.
    let bytes = history [Write 0 0, Take 1 [0], Take 2 [0], Write 1 0, Write 2 0, Take 0 [1, 2], Write 0 0]
        store = foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
        merged = eventIdOf (last bytes)
        message = History lab [merged] 1
        sent = [eventIdOf b | Events bs <- answer store message, b <- bs]
        twins = [eventIdOf b | b <- bytes, fmap eventRank (lookupEvent (eventIdOf b) store) == Just 1]
    length twins `shouldBe` 2
    sent `shouldBe` [maximum twins]
    fromRead (everything store) message `shouldBe` Just (answer store message)
