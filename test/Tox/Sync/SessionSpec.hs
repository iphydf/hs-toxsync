{-# LANGUAGE OverloadedStrings #-}
module Tox.Sync.SessionSpec (spec) where

import qualified Data.ByteString    as BS
import           Data.List          (nub)
import qualified Data.List          as List
import qualified Data.Map.Strict    as Map
import qualified Data.Text          as Text
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Sync.Event
import           Tox.Sync.Fact      (Facts, Subject (..), Value (..), noFacts,
                                     updateFacts)
import           Tox.Sync.Frame     (maxMessage)
import           Tox.Sync.Histories
import           Tox.Sync.Id
import           Tox.Sync.Protocol
import qualified Tox.Sync.Replica   as Replica
import           Tox.Sync.Session
import           Tox.Sync.Store

-- | Convert every stored event into a 'Walked' row.
everything :: EventStore -> Map.Map EventId Walked
everything store = Map.fromList
  [ (i, Walked (eventRank e) (eventGraph e) bytes [(p, eventRank pe) | p <- eventParents e, Just pe <- [lookupEvent p store]])
  | i <- concatMap (`idsIn` store) (storeGraphs store), Just e <- [lookupEvent i store], Just bytes <- [eventBytes i store] ]

-- | Answer a session message using pre-loaded 'Walked' rows.
fromRead :: Map.Map EventId Walked -> SessionMessage -> Maybe [SessionMessage]
fromRead found message = answered <$> reading message
  where
    answered = \r -> case r of
      ReadEvents ids            -> eventsAnswer ids (Map.map walkedBytes found)
      ReadHistory g start limit -> historyAnswer g start limit found

spec :: Spec
spec = describe "session storage reads" $ do
  it "answers Want identically to EventStore" $
    property $ \steps keys picks absent ->
      let bytes = arriving keys [] (history steps)
          store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          ids = nub (map eventIdOf bytes)
          asked = [ids !! (p `mod` length ids) | not (null ids), p <- picks]
                  ++ [EventId (BS.replicate 32 a) | a <- absent]
      in fromRead (everything store) (Want asked) === Just (answer store (Want asked))

  it "answers History identically to EventStore for any limit" $
    checkCoverage $ mapSize (min 50) $ \steps keys picks (Small g) (Small limit) ->
      let bytes = arriving keys [] (history steps)
          store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
          ids = nub (map eventIdOf bytes)
          start = [ids !! (p `mod` length ids) | not (null ids), p <- picks]
          graph = graphIds !! (g `mod` length graphIds)
          walked = ancestors start (limit + 1) store
          message = History graph start (fromIntegral limit)
      in cover 20 (length walked > limit) "with the limit cutting the walk"
         $ fromRead (everything store) message === Just (answer store message)

  it "breaks rank ties identically to EventStore" $ do
    -- Branch from the initial event on two devices and merge on the first.
    let bytes = history [Write 0 0, Take 1 [0], Take 2 [0], Write 1 0, Write 2 0, Take 0 [1, 2], Write 0 0]
        store = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore bytes
        merged = eventIdOf (last bytes)
        message = History lab [merged] 1
        sent = [eventIdOf b | Events bs <- answer store message, b <- bs]
        twins = [eventIdOf b | b <- bytes, fmap eventRank (lookupEvent (eventIdOf b) store) == Just 1]
    length twins `shouldBe` 2
    sent `shouldBe` [maximum twins]
    fromRead (everything store) message `shouldBe` Just (answer store message)

  it "chunks large live fact snapshots under maxMessage while preserving state" $ do
    factBatches [] True `shouldBe` [Facts [] True]
    factBatches [] False `shouldBe` []
    let fs =
          [ (FriendSubject (PublicKey (BS.pack (fromIntegral (i `div` 256) : fromIntegral (i `mod` 256) : replicate 30 0))),
             Name ("Friend number " <> Text.pack (show i) <> " with a longer display name"))
          | i <- [0 .. 2500 :: Int] ]
        msgs = factBatches fs True
        applyAll :: Facts -> [SessionMessage] -> Facts
        applyAll = List.foldl' (\acc m -> case m of
          Facts chunk True  -> updateFacts chunk noFacts
          Facts chunk False -> updateFacts chunk acc
          _                 -> acc)
    length msgs `shouldSatisfy` (> 1)
    map (\m -> case m of Facts _ a -> a; _ -> False) msgs `shouldBe` (True : replicate (length msgs - 1) False)
    all (\m -> BS.length (encodeMessage m) <= maxMessage) msgs `shouldBe` True
    applyAll (updateFacts [(AccountSubject, Name "stale")] noFacts) msgs `shouldBe` updateFacts fs noFacts

  it "merges Read markers monotonically and syncs them on connect" $ do
    let e1 = EventId (BS.replicate 32 0x11)
        e2 = EventId (BS.replicate 32 0x22)
        e3 = EventId (BS.replicate 32 0x33)
        -- mergeRead never regresses backwards.
        (adv1, m1) = mergeRead [ReadMark lab 10 e2] Map.empty
        (adv2, m2) = mergeRead [ReadMark lab 5 e1, ReadMark lab 10 e1] m1
        (adv3, m3) = mergeRead [ReadMark lab 10 e3] m2
    adv1 `shouldBe` [ReadMark lab 10 e2]
    adv2 `shouldBe` []
    m2 `shouldBe` m1
    adv3 `shouldBe` [ReadMark lab 10 e3]
    Map.lookup lab m3 `shouldBe` Just (10, e3)
    -- readBatches chunks large read maps under maxMessage.
    let many = [ReadMark (chatGraph (GroupChat (BS.pack (fromIntegral (i `div` 256) : fromIntegral (i `mod` 256) : replicate 30 0)))) (fromIntegral i) e1 | i <- [0 .. 1500 :: Int]]
        rMsgs = readBatches many
    length rMsgs `shouldSatisfy` (> 1)
    all (\m -> BS.length (encodeMessage m) <= maxMessage) rMsgs `shouldBe` True
    -- Replica markRead sends nothing offline, sends Read on Hello, and ignores stale incoming Read.
    let rep0 = Replica.newReplica (devices !! 1) alice emptyStore
        (offMsgs, rep1) = Replica.markRead lab 10 e2 rep0
        (helloReplies, rep2) = Replica.received hello rep1
        (_, rep3) = Replica.received (Read [ReadMark lab 5 e1]) rep2
        (sameMsgs, rep4) = Replica.markRead lab 10 e2 rep3
        (liveMsgs, rep5) = Replica.markRead lab 12 e3 rep4
    offMsgs `shouldBe` []
    helloReplies `shouldBe` [summary emptyStore, Read [ReadMark lab 10 e2]]
    Map.lookup lab (Replica.replicaRead rep3) `shouldBe` Just (10, e2)
    sameMsgs `shouldBe` []
    liveMsgs `shouldBe` [Read [ReadMark lab 12 e3]]
    Map.lookup lab (Replica.replicaRead rep5) `shouldBe` Just (12, e3)
