{-# LANGUAGE LambdaCase #-}
-- | Shared session protocol logic for both peers: send a 'Summary', reply with
-- 'Heads' where graph digests differ, request missing heads with 'Want', and
-- answer 'Want' and 'History' queries from local storage.
module Tox.Sync.Session
  ( summary
  , summaryOf
  , headsFor
  , headsAnswer
  , want
  , batches
  , factBatches
  , readBatches
  , mergeRead
  , answer
  , maxHistory
  , Reading (..)
  , reading
  , answerRead
  , Walked (..)
  , eventsAnswer
  , historyAnswer
  ) where

import qualified Data.ByteString   as BS
import           Data.Map.Strict   (Map)
import qualified Data.Map.Strict   as Map
import           Data.Maybe        (mapMaybe)
import qualified Data.Schema.Codec as Codec
import qualified Data.Set          as Set
import           Data.Word         (Word64)

import           Tox.Sync.Event
import qualified Tox.Sync.Fact     as Fact
import           Tox.Sync.Id
import           Tox.Sync.Protocol
import           Tox.Sync.Store

-- | Cap batch size so large sync replies do not block live events.
maxEventsBytes :: Int
maxEventsBytes = 64 * 1024

maxWant :: Int
maxWant = 64

-- | Maximum number of events returned for a single 'History' query.
maxHistory :: Word64
maxHistory = 500

summary :: EventStore -> SessionMessage
summary = summaryOf . allHeads

-- | Build a 'Summary' message from the current graph heads.
summaryOf :: [(GraphId, [EventId])] -> SessionMessage
summaryOf heads = Summary [(g, headsDigest hs) | (g, hs) <- heads]

-- | Return 'Heads' messages for local graphs that differ from (or are missing
-- in) the remote summary. Remote-only graphs will arrive when the peer answers
-- our 'Summary'.
headsFor :: EventStore -> [(GraphId, HeadsDigest)] -> [SessionMessage]
headsFor = headsOf' . allHeads

headsOf' :: [(GraphId, [EventId])] -> [(GraphId, HeadsDigest)] -> [SessionMessage]
headsOf' heads theirs =
  [Heads g hs | (g, hs) <- heads, Map.lookup g theirs' /= Just (headsDigest hs)]
  where theirs' = Map.fromList theirs

-- | Answer a 'Summary' or 'Heads' message using our local heads and membership
-- predicate. Storage reads handle 'Want' and 'History' separately.
headsAnswer :: [(GraphId, [EventId])] -> (EventId -> Bool) -> SessionMessage -> [SessionMessage]
headsAnswer heads have = \case
  Summary theirs -> headsOf' heads theirs
  Heads _ hs -> want (filter (not . have) hs)
  _ -> []

want :: [EventId] -> [SessionMessage]
want [] = []
want ids = Want chunk : want rest
  where (chunk, rest) = splitAt maxWant ids

-- | Split encoded events into 'Events' messages of at most 'maxEventsBytes'.
batches :: [BS.ByteString] -> [SessionMessage]
batches = go [] 0
  where
    go [] _ [] = []
    go batch _ [] = [Events (reverse batch)]
    go batch size (e : es)
      | size + BS.length e > maxEventsBytes && not (null batch) = Events (reverse batch) : go [e] (BS.length e) es
      | otherwise = go (e : batch) (size + BS.length e) es

-- | Split live facts into 'Facts' messages of at most 'maxEventsBytes' each.
-- When @everything@ is 'True', the first message carries @all = True@ (even if
-- the list is empty, so the receiver clears prior live facts) and any following
-- chunks carry @all = False@.
factBatches :: [(Fact.Subject, Fact.Value)] -> Bool -> [SessionMessage]
factBatches [] True = [Facts [] True]
factBatches [] False = []
factBatches facts everything = go everything [] 0 facts
  where
    factBytes f = BS.length (Codec.encode f)
    go _ [] _ [] = []
    go isAll batch _ [] = [Facts (reverse batch) isAll]
    go isAll batch size (f : fs)
      | size + n > maxEventsBytes && not (null batch) =
          Facts (reverse batch) isAll : go False [f] n fs
      | otherwise = go isAll (f : batch) (size + n) fs
      where n = factBytes f

-- | Split read markers into 'Read' messages of at most 'maxEventsBytes' each.
readBatches :: [ReadMark] -> [SessionMessage]
readBatches [] = []
readBatches entries = go [] 0 entries
  where
    entryBytes e = BS.length (Codec.encode e)
    go [] _ [] = []
    go batch _ [] = [Read (reverse batch)]
    go batch size (e : es)
      | size + n > maxEventsBytes && not (null batch) =
          Read (reverse batch) : go [e] n es
      | otherwise = go (e : batch) (size + n) es
      where n = entryBytes e

-- | Merge incoming read markers into a map using monotonic 'max' per graph.
-- This returns the entries that strictly advanced the map alongside the
-- updated map.
mergeRead
  :: [ReadMark]
  -> Map GraphId (Word64, EventId)
  -> ([ReadMark], Map GraphId (Word64, EventId))
mergeRead entries m0 = (reverse advanced, m1)
  where
    (advanced, m1) = foldl step ([], m0) entries
    step (acc, m) entry@(ReadMark g rank eid) =
      let pos = (rank, eid)
      in case Map.lookup g m of
           Just cur | pos <= cur -> (acc, m)
           _                     -> (entry : acc, Map.insert g pos m)

-- | Compute session replies that only need the store. Callers should handle
-- 'Events' and 'Facts' directly so they can validate incoming data.
answer :: EventStore -> SessionMessage -> [SessionMessage]
answer store message = case message of
  Summary theirs -> headsFor store theirs
  Heads _ hs -> want (filter (not . (`member` store)) hs)
  Want ids -> batches (mapMaybe (`eventBytes` store) (take maxWant ids))
  History g before limit ->
    batches [ b | i <- ancestors before (fromIntegral (min limit maxHistory)) store
                , Just e <- [lookupEvent i store], eventGraph e == g
                , Just b <- [eventBytes i store] ]
  _ -> []

-- | Storage read requests produced for incoming 'Want' and 'History' messages.
data Reading
  = ReadEvents [EventId]
    -- ^ Read up to 'maxWant' events by ID for a 'Want' message.
  | ReadHistory GraphId [EventId] Int
    -- ^ Walk up to 'maxHistory' ancestors for a 'History' message.
  deriving (Eq, Show)

reading :: SessionMessage -> Maybe Reading
reading = \case
  Want ids -> Just (ReadEvents (take maxWant ids))
  History g before limit -> Just (ReadHistory g before (fromIntegral (min limit maxHistory)))
  _ -> Nothing

-- | Answer a 'Reading' request from an in-memory 'EventStore'.
answerRead :: EventStore -> Reading -> [SessionMessage]
answerRead store = \case
  ReadEvents ids -> answer store (Want ids)
  ReadHistory g before limit -> answer store (History g before (fromIntegral limit))

-- | Build 'Events' replies for a 'Want' request. This preserves the requested
-- ID order.
eventsAnswer :: [EventId] -> Map EventId BS.ByteString -> [SessionMessage]
eventsAnswer ids found = batches (mapMaybe (`Map.lookup` found) ids)

-- | Event metadata and encoded bytes returned by a storage history read.
data Walked = Walked
  { walkedRank    :: Word64
  , walkedGraph   :: GraphId
  , walkedBytes   :: BS.ByteString
  , walkedParents :: [(EventId, Word64)]
    -- ^ Known parent IDs paired with their ranks.
  } deriving (Eq, Show)

-- | Build 'Events' replies for a 'History' request from the events returned by
-- storage. Because storage only returns the unordered candidate set, we repeat
-- the priority-queue walk here to match 'ancestors'.
historyAnswer :: GraphId -> [EventId] -> Int -> Map EventId Walked -> [SessionMessage]
historyAnswer g before limit found =
  batches [ walkedBytes w | i <- go initial seen0 [], Just w <- [Map.lookup i found], walkedGraph w == g ]
  where
    ranks = Map.fromList [p | w <- Map.elems found, p <- walkedParents w]
    push (queue, seen) i = case Map.lookup i ranks of
      Just r | not (Set.member i seen) -> (Set.insert (r, i) queue, Set.insert i seen)
      _ -> (queue, seen)
    (initial, seen0) = foldl push (Set.empty, Set.empty)
      [p | i <- before, Just w <- [Map.lookup i found], (p, _) <- walkedParents w]
    go queue seen taken
      | length taken >= limit = reverse taken
      | otherwise = case Set.maxView queue of
          Nothing -> reverse taken
          Just ((_, i), rest) ->
            let parents = maybe [] (map fst . walkedParents) (Map.lookup i found)
                (queue', seen') = foldl push (rest, seen) parents
            in go queue' seen' (i : taken)
