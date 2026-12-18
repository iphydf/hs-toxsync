{-# LANGUAGE StrictData #-}
-- | All events a device knows, with each graph's heads.
module Tox.Sync.Store
  ( EventStore
  , emptyStore
  , maxEvent
  , maxRank
  , insert
  , create
  , lookupEvent
  , member
  , eventBytes
  , storeGraphs
  , storedIds
  , storedCount
  , storedByteCount
  , headsOf
  , allHeads
  , countIn
  , idsIn
  , missing
  , frontier
  , lowestRank
  , ancestors
  , reaches
  , byRank
  , displayOrder
  ) where

import qualified Data.ByteString  as BS
import           Data.List        (sortOn)
import           Data.Map.Strict  (Map)
import qualified Data.Map.Strict  as Map
import           Data.Maybe       (mapMaybe)
import           Data.Set         (Set)
import qualified Data.Set         as Set
import           Data.Word        (Word64)
import           Tox.Sync.Setting (Time)

import           Tox.Sync.Event
import           Tox.Sync.Id

-- | Stored events. They are forwarded as received, so every device computes
-- the same IDs.
data Stored = Stored
  { storedEvent :: Event
  , storedBytes :: BS.ByteString
  }

data EventStore = EventStore
  { events     :: Map EventId Stored
  , graphs     :: Map GraphId [EventId]
  , heads      :: Map GraphId [EventId]
  , referenced :: Map GraphId (Set EventId)
    -- ^ Parents of each graph's events.
  , waiting    :: Map EventId (Set EventId)
    -- ^ The events waiting for each parent we don't have yet.
  , gaps       :: Map GraphId (Set EventId)
    -- ^ The events with a parent we don't have yet, per graph. This is the
    -- 'frontier'.
  , lowest     :: Map GraphId Word64
    -- ^ The lowest rank per graph.
  , byteCount  :: Int
    -- ^ The size of all the events as they came.
  }

emptyStore :: EventStore
emptyStore = EventStore Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty 0

maxEvent :: Int
maxEvent = 64 * 1024

-- | Ranks stay below this, so 1 more always fits, also as doubles.
maxRank :: Word64
maxRank = 2 ^ (53 :: Int)

-- | Add an event from its bytes, unless the store has it already.
insert :: BS.ByteString -> EventStore -> Either String (EventId, EventStore)
insert bytes store
  | BS.length bytes > maxEvent = Left "Event too long"
  | member i store = Right (i, store)
  | otherwise = do
      event <- decodeEvent bytes
      checkRank event store
      pure (i, add i event bytes store)
  where
    i = eventIdOf bytes

-- | Check that the rank is 1 more than the highest rank of the parents. We can
-- only check the parents we have (the others may come later, as history pages
-- arrive newest first).
checkRank :: Event -> EventStore -> Either String ()
checkRank event store
  | fits = Right ()
  | otherwise = Left "Rank doesn't follow its parents'"
  where
    known = map eventRank (mapMaybe (`lookupEvent` store) (eventParents event))
    fits = eventRank event < maxRank && case known of
      [] -> True
      _ | length known == length (eventParents event) -> eventRank event == maximum known + 1
        | otherwise -> eventRank event > maximum known

-- | Create a new event after every head of its graph.
create :: GraphId -> PublicKey -> Time -> Content -> EventStore -> (EventId, BS.ByteString, EventStore)
create graph author time c store = (i, bytes, add i event bytes store)
  where
    parents = Set.toAscList (Set.fromList (headsOf graph store))
    rank = maybe 0 (+ 1) (maximumMay (map eventRank (mapMaybe (`lookupEvent` store) parents)))
    event = Event graph author parents rank time c
    bytes = encodeEvent event
    i = eventIdOf bytes
    maximumMay [] = Nothing
    maximumMay xs = Just (maximum xs)

add :: EventId -> Event -> BS.ByteString -> EventStore -> EventStore
add i event bytes store = store
  { events = Map.insert i (Stored event bytes) (events store)
  , graphs = Map.insertWith (++) graph [i] (graphs store)
  , heads = Map.insert graph heads' (heads store)
  , referenced = Map.insert graph (Set.union refs (Set.fromList (eventParents event))) (referenced store)
  , waiting = foldl (\m p -> Map.insertWith Set.union p (Set.singleton i) m) (Map.delete i (waiting store)) absent
  , gaps = (if null absent then id else Map.insertWith Set.union graph (Set.singleton i))
      (foldl (\m c -> Map.adjust (Set.delete c) (graphOf c) m) (gaps store) complete)
  , lowest = Map.insertWith min graph (eventRank event) (lowest store)
  , byteCount = byteCount store + if member i store then 0 else BS.length bytes
  }
  where
    graph = eventGraph event
    refs = Map.findWithDefault Set.empty graph (referenced store)
    absent = filter (not . (`member` store)) (eventParents event)
    -- The events for which this was the last missing parent.
    complete = [ c | c <- Set.toList (Map.findWithDefault Set.empty i (waiting store))
                   , all (\p -> p == i || member p store) (maybe [] eventParents (lookupEvent c store)) ]
    graphOf c = maybe graph eventGraph (lookupEvent c store)
    kept = filter (`notElem` eventParents event) (headsOf graph store)
    heads' = if Set.member i refs then kept else kept ++ [i]

lookupEvent :: EventId -> EventStore -> Maybe Event
lookupEvent i = fmap storedEvent . Map.lookup i . events

member :: EventId -> EventStore -> Bool
member i = Map.member i . events

eventBytes :: EventId -> EventStore -> Maybe BS.ByteString
eventBytes i = fmap storedBytes . Map.lookup i . events

storedIds :: EventStore -> Set EventId
storedIds = Map.keysSet . events

storedCount :: EventStore -> Int
storedCount = Map.size . events

storedByteCount :: EventStore -> Int
storedByteCount = byteCount

storeGraphs :: EventStore -> [GraphId]
storeGraphs = Map.keys . graphs

headsOf :: GraphId -> EventStore -> [EventId]
headsOf g = Map.findWithDefault [] g . heads

allHeads :: EventStore -> [(GraphId, [EventId])]
allHeads = Map.toList . heads

countIn :: GraphId -> EventStore -> Int
countIn g = length . idsIn g

-- | Get the events of a graph, last added first.
idsIn :: GraphId -> EventStore -> [EventId]
idsIn g = Map.findWithDefault [] g . graphs

eventsIn :: GraphId -> EventStore -> [(EventId, Event)]
eventsIn g store = [(i, storedEvent (events store Map.! i)) | i <- idsIn g store]

missing :: GraphId -> EventStore -> Set EventId
missing g store =
  Set.fromList [p | (_, e) <- frontier g store, p <- eventParents e, not (member p store)]

-- | Get the events where our history stops, or has a gap.
frontier :: GraphId -> EventStore -> [(EventId, Event)]
frontier g store =
  [(i, e) | i <- Set.toList (Map.findWithDefault Set.empty g (gaps store)), Just e <- [lookupEvent i store]]

lowestRank :: GraphId -> EventStore -> Maybe Word64
lowestRank g = Map.lookup g . lowest

-- | Get up to this many ancestors of the events, newest (highest rank) first.
ancestors :: [EventId] -> Int -> EventStore -> [EventId]
ancestors start limit store = go initial seen0 []
  where
    rankOf i = eventRank <$> lookupEvent i store
    push (queue, seen) i = case rankOf i of
      Just r | not (Set.member i seen) -> (Set.insert (r, i) queue, Set.insert i seen)
      _ -> (queue, seen)
    (initial, seen0) =
      foldl push (Set.empty, Set.empty) [p | i <- start, e <- maybe [] pure (lookupEvent i store), p <- eventParents e]
    go queue seen found
      | length found >= limit = reverse found
      | otherwise = case Set.maxView queue of
          Nothing -> reverse found
          Just ((_, i), rest) ->
            let parents = maybe [] eventParents (lookupEvent i store)
                (queue', seen') = foldl push (rest, seen) parents
            in go queue' seen' (i : found)

-- | Check whether a stored event is one of the given heads or an ancestor of
-- any of them. Returns 'False' if the event is not in the store.
reaches :: [EventId] -> EventId -> EventStore -> Bool
reaches tips event store = maybe False (\e -> go (eventRank e) Set.empty tips) (lookupEvent event store)
  where
    go _ _ [] = False
    go rank seen (i : todo)
      | i == event = True
      -- Parents have strictly lower ranks than children, so we can stop at or
      -- below the target rank.
      | Just e <- lookupEvent i store, eventRank e > rank, Set.notMember i seen =
          go rank (Set.insert i seen) (eventParents e ++ todo)
      | otherwise = go rank seen todo

-- | Get the events by rank, then ID (the order that last-writer-wins applies
-- them in).
byRank :: GraphId -> EventStore -> [(EventId, Event)]
byRank g = sortOn (\(i, e) -> (eventRank e, i)) . eventsIn g

-- | Get the events by rank, effective time, then ID. The effective time of an
-- event is never before that of its parents, so a fast clock can't move an
-- event back in history.
displayOrder :: GraphId -> EventStore -> [(EventId, Event)]
displayOrder g store = sortOn (\(i, e) -> (eventRank e, effective Map.! i, i)) ranked
  where
    ranked = byRank g store
    effective = foldl step Map.empty ranked
    step m (i, e) =
      Map.insert i (maximum (eventTime e : mapMaybe (`Map.lookup` m) (eventParents e))) m

