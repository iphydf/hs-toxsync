{-# LANGUAGE StrictData #-}
-- | Lightweight in-memory index of event metadata (graph IDs, ranks, heads,
-- and gaps) without storing event payloads. Callers persist the full events
-- separately.
module Tox.Sync.Index
  ( Index
  , emptyIndex
  , insert
  , create
  , add
  , restored
  , added
  , withoutAdded
  , member
  , rankOf
  , graphOf
  , graphs
  , headsOf
  , allHeads
  , frontier
  , missing
  , lacking
  , bare
  , lowestRank
  , indexedCount
  , indexedByteCount
  ) where

import qualified Data.ByteString       as BS
import           Data.ByteString.Short (ShortByteString)
import qualified Data.ByteString.Short as SBS
import           Data.Either           (partitionEithers)
import qualified Data.List             as List
import           Data.Map.Strict       (Map)
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (isJust, isNothing, mapMaybe)
import           Data.Set              (Set)
import qualified Data.Set              as Set
import qualified Data.Vector           as Boxed
import qualified Data.Vector.Unboxed   as Vector
import           Data.Word             (Word64)
import           Tox.Sync.Setting      (Time)

import           Tox.Sync.Event
import           Tox.Sync.Id
import           Tox.Sync.Store        (maxEvent, maxRank)

-- | Unpinned copied event or graph ID. This avoids retaining the backing buffer
-- of the full encoded event.
type Key = ShortByteString

data Indexed = Indexed
  { indexedGraph :: Key
    -- ^ Graph key for this event (interned so events in a graph share one key).
  , indexedRank  :: {-# UNPACK #-} Word64
  }

-- | Missing parents and total parent count for an event at a history gap.
data Gap = Gap
  { gapParents :: Int
  , gapMissing :: Set Key
  }

-- | Compact sorted-array storage for events loaded at startup. Building a
-- 'Map' for large histories is much slower and creates heavy GC overhead.
data Stored = Stored
  { storedIds      :: BS.ByteString
    -- ^ Concatenated 32-byte event IDs (length 'idSize' per entry).
  , storedPrefixes :: Vector.Vector Word64
    -- ^ First 8 bytes of each ID, used for binary search.
  , storedGraphs   :: Vector.Vector Int
    -- ^ Index into 'storedKeys' for this event.
  , storedRanks    :: Vector.Vector Word64
  , storedKeys     :: Boxed.Vector Key
  }

data Index = Index
  { stored    :: Stored
    -- ^ Events loaded from persistent storage when the index was restored.
  , indexed   :: Map Key Indexed
    -- ^ Events inserted after startup.
  , heads     :: Map Key [Key]
  , waiting   :: Map Key (Set Key)
    -- ^ Events waiting on each missing parent ID.
  , gaps      :: Map Key (Map Key Gap)
    -- ^ Frontier events with missing parents, grouped by graph.
  , lowest    :: Map Key Word64
  , count     :: Int
  , byteCount :: Int
  , recent    :: [(EventId, Event, BS.ByteString)]
    -- ^ Events inserted or created since 'withoutAdded' (newest first).
  }

emptyIndex :: Index
emptyIndex = Index (Stored BS.empty Vector.empty Vector.empty Vector.empty Boxed.empty) Map.empty Map.empty Map.empty Map.empty Map.empty 0 0 []

keyOf :: BS.ByteString -> Key
keyOf = SBS.toShort

eventKey :: EventId -> Key
eventKey (EventId i) = keyOf i

graphKey :: GraphId -> Key
graphKey (GraphId g) = keyOf g

idSize :: Int
idSize = 32

prefix :: BS.ByteString -> Word64
prefix = BS.foldl' (\n byte -> n * 256 + fromIntegral byte) 0 . BS.take 8

-- | Find the position of a stored event.
position :: EventId -> Stored -> Maybe Int
position (EventId i) events = from 0 (Vector.length (storedPrefixes events))
  where
    wanted = prefix i
    -- Find the first ID with this prefix.
    from low high
      | low >= high = matching low
      | storedPrefixes events Vector.! middle < wanted = from (middle + 1) high
      | otherwise = from low middle
      where middle = (low + high) `div` 2
    matching n
      | storedPrefixes events Vector.!? n /= Just wanted = Nothing
      | storedId events n == i = Just n
      | otherwise = matching (n + 1)

storedId :: Stored -> Int -> BS.ByteString
storedId events n = BS.take idSize (BS.drop (n * idSize) (storedIds events))

storedAt :: Stored -> Int -> Indexed
storedAt events n = Indexed (storedKeys events Boxed.! (storedGraphs events Vector.! n)) (storedRanks events Vector.! n)

find :: EventId -> Index -> Maybe Indexed
find i index = case Map.lookup (eventKey i) (indexed index) of
  Nothing -> storedAt (stored index) <$> position i (stored index)
  known   -> known

-- | Reuse the existing interned graph key from the index if present.
interned :: Key -> Index -> Key
interned g index = maybe g (\n -> fst (Map.elemAt n (heads index))) (Map.lookupIndex g (heads index))

-- | Decode and insert a raw event if it is not already present. This returns
-- the decoded 'Event' so the caller can persist it.
insert :: BS.ByteString -> Index -> Either String (EventId, Maybe Event, Index)
insert bytes index
  | BS.length bytes > maxEvent = Left "Event too long"
  | member i index = Right (i, Nothing, index)
  | otherwise = do
      event <- decodeEvent bytes
      checkRank event index
      pure (i, Just event, noted i event bytes (add i event (BS.length bytes) index))
  where
    i = eventIdOf bytes

-- | Verify that the rank is one greater than the maximum parent rank. We can
-- only check parents already in the index, because missing parents may arrive
-- later when history pages are fetched newest-first.
checkRank :: Event -> Index -> Either String ()
checkRank event index
  | fits = Right ()
  | otherwise = Left "Rank does not follow parent ranks"
  where
    known = mapMaybe (`rankOf` index) (eventParents event)
    fits = eventRank event < maxRank && case known of
      [] -> True
      _ | length known == length (eventParents event) -> eventRank event == maximum known + 1
        | otherwise -> eventRank event > maximum known

-- | Author a new event parented on all current heads of the graph.
create :: GraphId -> PublicKey -> Time -> Content -> Index -> (EventId, BS.ByteString, Index)
create g author time c index = (i, bytes, noted i event bytes (add i event (BS.length bytes) index))
  where
    parents = Set.toAscList (Set.fromList (headsOf g index))
    rank = maybe 0 (+ 1) (maximumMay (mapMaybe (`rankOf` index) parents))
    event = Event g author parents rank time c
    bytes = encodeEvent event
    i = eventIdOf bytes
    maximumMay [] = Nothing
    maximumMay xs = Just (maximum xs)

noted :: EventId -> Event -> BS.ByteString -> Index -> Index
noted i event bytes index = index { recent = (i, event, bytes) : recent index }

-- | Return events inserted or created since 'withoutAdded', in insertion order.
added :: Index -> [(EventId, Event, BS.ByteString)]
added = reverse . recent

withoutAdded :: Index -> Index
withoutAdded index = index { recent = [] }

-- | Rebuild an index from persisted event metadata (ID, graph, rank, byte
-- size) and @(child, parent)@ edges. Pre-sorting by ID can avoid extra work.
restored :: [(EventId, GraphId, Word64, Int)] -> [(EventId, EventId)] -> Index
restored unsorted links = emptyIndex
  { stored = events
  , heads = Map.fromListWith (++) [(indexedGraph (storedAt events n), [keyOf (storedId events n)]) | n <- [size - 1, size - 2 .. 0], not (followed Vector.! n)]
  , waiting = Map.fromListWith Set.union [(eventKey p, Set.singleton (eventKey c)) | (c, p) <- absent]
  , gaps = Map.fromListWith Map.union
      [ (indexedGraph e, Map.singleton (eventKey c) (Gap (Set.size parents) (Set.map eventKey (Set.filter (isNothing . (`position` events)) parents))))
      | (c, parents) <- Map.toList atGaps, Just e <- [storedAt events <$> position c events] ]
  , lowest = Map.fromListWith min [(indexedGraph e, indexedRank e) | e <- map (storedAt events) [0 .. size - 1]]
  , count = size
  , byteCount = sum [bytes | (_, _, _, bytes) <- rows]
  }
  where
    rows = List.sortOn (\(i, _, _, _) -> i) unsorted
    size = length rows
    graphIds = Set.fromList [g | (_, g, _, _) <- rows]
    events = Stored
      { storedIds = BS.concat [i | (EventId i, _, _, _) <- rows]
      , storedPrefixes = Vector.fromListN size [prefix i | (EventId i, _, _, _) <- rows]
      , storedGraphs = Vector.fromListN size [Set.findIndex g graphIds | (_, g, _, _) <- rows]
      , storedRanks = Vector.fromListN size [rank | (_, _, rank, _) <- rows]
      , storedKeys = Boxed.fromList (map graphKey (Set.toAscList graphIds))
      }
    (absent, present) = partitionEithers [maybe (Left link) (Right . (,) c) (position p events) | link@(c, p) <- links]
    children = Set.fromList (map fst absent)
    atGaps = Map.fromListWith Set.union [(c, Set.singleton p) | (c, p) <- links, Set.member c children]
    -- Mark events with a child in the same graph.
    followed = Vector.replicate size False Vector.//
      [ (n, True)
      | (c, n) <- present, Just m <- [position c events]
      , storedGraphs events Vector.! n == storedGraphs events Vector.! m ]

-- | Add a validated event to the index. Callers must ensure the event is not
-- already indexed.
add :: EventId -> Event -> Int -> Index -> Index
add i event = addKeyed i (eventGraph event) (eventRank event) (eventParents event)

addKeyed :: EventId -> GraphId -> Word64 -> [EventId] -> Int -> Index -> Index
addKeyed i graph rank eventParents' size index = index
  { indexed = Map.insert k (Indexed g rank) (indexed index)
  , heads = Map.insert g heads' (heads index)
  , waiting = List.foldl' (\m p -> Map.insertWith Set.union p (Set.singleton k) m) (Map.delete k (waiting index)) absent
  , gaps = (if null absent then id else Map.insertWith Map.union g (Map.singleton k (Gap (Set.size (Set.fromList parents)) (Set.fromList absent))))
      (List.foldl' filled (gaps index) children)
  , lowest = Map.insertWith min g rank (lowest index)
  , count = count index + 1
  , byteCount = byteCount index + size
  }
  where
    k = eventKey i
    g = interned (graphKey graph) index
    parents = map eventKey eventParents'
    absent = map eventKey (filter (not . (`member` index)) eventParents')
    children = Set.toList (Map.findWithDefault Set.empty k (waiting index))
    -- Remove this event from the missing parents of the child.
    filled m c = case find (EventId (SBS.fromShort c)) index of
      Nothing -> m
      Just ci -> Map.update (nonEmpty . Map.update (stillMissing . (\gap -> gap { gapMissing = Set.delete k (gapMissing gap) })) c) (indexedGraph ci) m
    stillMissing gap = if Set.null (gapMissing gap) then Nothing else Just gap
    nonEmpty :: Map Key Gap -> Maybe (Map Key Gap)
    nonEmpty x = if Map.null x then Nothing else Just x
    -- If a child in this graph arrived earlier and already references this
    -- event as a parent, this event is not a head.
    referenced = any (maybe False ((== g) . indexedGraph) . (`find` index) . EventId . SBS.fromShort) children
    kept = filter (`notElem` parents) (Map.findWithDefault [] g (heads index))
    heads' = if referenced then kept else kept ++ [k]

member :: EventId -> Index -> Bool
member i = isJust . find i

rankOf :: EventId -> Index -> Maybe Word64
rankOf i = fmap indexedRank . find i

graphOf :: EventId -> Index -> Maybe GraphId
graphOf i = fmap (GraphId . SBS.fromShort . indexedGraph) . find i

graphs :: Index -> [GraphId]
graphs = map (GraphId . SBS.fromShort) . Map.keys . heads

headsOf :: GraphId -> Index -> [EventId]
headsOf g = map (EventId . SBS.fromShort) . Map.findWithDefault [] (graphKey g) . heads

allHeads :: Index -> [(GraphId, [EventId])]
allHeads = map (\(g, hs) -> (GraphId (SBS.fromShort g), map (EventId . SBS.fromShort) hs)) . Map.toList . heads

-- | Return frontier events with missing parents in this graph and their ranks.
-- These mark where local history ends or has a gap.
frontier :: GraphId -> Index -> [(EventId, Word64)]
frontier g index =
  [ (i, rank)
  | k <- Map.keys (Map.findWithDefault Map.empty (graphKey g) (gaps index))
  , let i = EventId (SBS.fromShort k)
  , Just rank <- [rankOf i index] ]

missing :: GraphId -> Index -> Set EventId
missing g = Set.map (EventId . SBS.fromShort) . Set.unions . map gapMissing . Map.elems . Map.findWithDefault Map.empty (graphKey g) . gaps

gapOf :: EventId -> Index -> Maybe Gap
gapOf i index = do
  e <- find i index
  Map.lookup (eventKey i) =<< Map.lookup (indexedGraph e) (gaps index)

-- | Return the missing parent IDs for a frontier event.
lacking :: EventId -> Index -> [EventId]
lacking i = maybe [] (map (EventId . SBS.fromShort) . Set.toAscList . gapMissing) . gapOf i

-- | Whether all parents of this frontier event are still missing from the
-- index.
bare :: EventId -> Index -> Bool
bare i = maybe False (\gap -> Set.size (gapMissing gap) == gapParents gap) . gapOf i

lowestRank :: GraphId -> Index -> Maybe Word64
lowestRank g = Map.lookup (graphKey g) . lowest

indexedCount :: Index -> Int
indexedCount = count

-- | Total encoded byte size of all indexed events.
indexedByteCount :: Index -> Int
indexedByteCount = byteCount
