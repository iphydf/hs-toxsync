{-# LANGUAGE LambdaCase #-}
-- | What both ends of a session do: send a 'Summary', answer the other's
-- with 'Heads' where they're different, ask with 'Want' for missing heads,
-- and answer 'Want' and 'History' from their own store.
module Tox.Sync.Session
  ( summary
  , summaryOf
  , headsFor
  , headsAnswer
  , want
  , batches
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
import qualified Data.Set          as Set
import           Data.Word         (Word64)

import           Tox.Sync.Event
import           Tox.Sync.Id
import           Tox.Sync.Protocol
import           Tox.Sync.Store

-- | Keeps replies small, so live events aren't stuck behind them.
maxEventsBytes :: Int
maxEventsBytes = 64 * 1024

maxWant :: Int
maxWant = 64

-- | Max events in a 'History' answer.
maxHistory :: Word64
maxHistory = 500

summary :: EventStore -> SessionMessage
summary = summaryOf . allHeads

-- | Make our summary from the heads of each graph.
summaryOf :: [(GraphId, [EventId])] -> SessionMessage
summaryOf heads = Summary [(g, headsDigest hs) | (g, hs) <- heads]

-- | Our heads of graphs the other side has differently or not at all. Graphs
-- only they have come back in their 'Heads' for our summary.
headsFor :: EventStore -> [(GraphId, HeadsDigest)] -> [SessionMessage]
headsFor = headsOf' . allHeads

headsOf' :: [(GraphId, [EventId])] -> [(GraphId, HeadsDigest)] -> [SessionMessage]
headsOf' heads theirs =
  [Heads g hs | (g, hs) <- heads, Map.lookup g theirs' /= Just (headsDigest hs)]
  where theirs' = Map.fromList theirs

-- | Answer a 'Summary' or 'Heads' from our heads and the events we have.
-- Reads answer 'Want' and 'History'.
headsAnswer :: [(GraphId, [EventId])] -> (EventId -> Bool) -> SessionMessage -> [SessionMessage]
headsAnswer heads have = \case
  Summary theirs -> headsOf' heads theirs
  Heads _ hs -> want (filter (not . have) hs)
  _ -> []

want :: [EventId] -> [SessionMessage]
want [] = []
want ids = Want chunk : want rest
  where (chunk, rest) = splitAt maxWant ids

-- | In as many 'Events' messages as they need.
batches :: [BS.ByteString] -> [SessionMessage]
batches = go [] 0
  where
    go [] _ [] = []
    go batch _ [] = [Events (reverse batch)]
    go batch size (e : es)
      | size + BS.length e > maxEventsBytes && not (null batch) = Events (reverse batch) : go [e] (BS.length e) es
      | otherwise = go (e : batch) (size + BS.length e) es

-- | Replies that only need the store. 'Events' and 'Facts' are for the
-- caller, which knows what to accept.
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

-- | Requests that only the keeper of the event bytes can answer.
data Reading
  = ReadEvents [EventId]
    -- ^ For a 'Want', at most 'maxWant' of them.
  | ReadHistory GraphId [EventId] Int
    -- ^ For a 'History', with the limit at most 'maxHistory'.
  deriving (Eq, Show)

reading :: SessionMessage -> Maybe Reading
reading = \case
  Want ids -> Just (ReadEvents (take maxWant ids))
  History g before limit -> Just (ReadHistory g before (fromIntegral (min limit maxHistory)))
  _ -> Nothing

-- | Answer a read from the store with 'answer'.
answerRead :: EventStore -> Reading -> [SessionMessage]
answerRead store = \case
  ReadEvents ids -> answer store (Want ids)
  ReadHistory g before limit -> answer store (History g before (fromIntegral limit))

-- | Answer a 'Want' from the bytes found, in the order asked.
eventsAnswer :: [EventId] -> Map EventId BS.ByteString -> [SessionMessage]
eventsAnswer ids found = batches (mapMaybe (`Map.lookup` found) ids)

-- | An event that a history read found, with the parents we have.
data Walked = Walked
  { walkedRank    :: Word64
  , walkedGraph   :: GraphId
  , walkedBytes   :: BS.ByteString
  , walkedParents :: [(EventId, Word64)]
    -- ^ The parents we have, and their ranks.
  } deriving (Eq, Show)

-- | Answer a 'History' from the events a read found: the asked ones and the
-- ancestors that 'ancestors' takes. We take those again here, in the same
-- order, as the read only says which.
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
