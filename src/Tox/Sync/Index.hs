{-# LANGUAGE StrictData #-}
-- | Index of events without their contents: graphs and ranks of events,
-- heads and gaps of graphs. The caller keeps the events.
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
import           Data.Int              (Int64)
import           Data.Map.Strict       (Map)
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (mapMaybe)
import           Data.Set              (Set)
import qualified Data.Set              as Set
import           Data.Word             (Word64)

import           Tox.Sync.Event
import           Tox.Sync.Id
import           Tox.Sync.Store        (maxEvent, maxRank)

-- | An event or graph ID in the index. Unpinned, and a copy, so the index
-- never keeps the bytes of an event alive.
type Key = ShortByteString

data Indexed = Indexed
  { indexedGraph :: Key
    -- ^ The graph of the event. Events of a graph share one key.
  , indexedRank  :: {-# UNPACK #-} Word64
  }

-- | An event at a gap. We keep its number of parents and the parents we lack.
data Gap = Gap
  { gapParents :: Int
  , gapMissing :: Set Key
  }

data Index = Index
  { indexed   :: Map Key Indexed
  , heads     :: Map Key [Key]
  , waiting   :: Map Key (Set Key)
    -- ^ The events waiting for each missing parent.
  , gaps      :: Map Key (Map Key Gap)
    -- ^ The events at a gap, per graph. This is the 'frontier'.
  , lowest    :: Map Key Word64
  , count     :: Int
  , byteCount :: Int
  , recent    :: [(EventId, Event, BS.ByteString)]
    -- ^ The events taken or made since 'withoutAdded', newest first.
  }

emptyIndex :: Index
emptyIndex = Index Map.empty Map.empty Map.empty Map.empty Map.empty 0 0 []

keyOf :: BS.ByteString -> Key
keyOf = SBS.toShort

eventKey :: EventId -> Key
eventKey (EventId i) = keyOf i

graphKey :: GraphId -> Key
graphKey (GraphId g) = keyOf g

-- | Get the key of the graph from the index, if it has one, to share it.
interned :: Key -> Index -> Key
interned g index = maybe g (\n -> fst (Map.elemAt n (heads index))) (Map.lookupIndex g (heads index))

-- | Add an event from its bytes, unless it's there already. The caller gets
-- the decoded event to keep.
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

-- | Check that the rank is 1 more than the highest rank of the parents. We
-- can only check the parents we have: the others may come later, as history
-- pages arrive newest first.
checkRank :: Event -> Index -> Either String ()
checkRank event index
  | fits = Right ()
  | otherwise = Left "Rank doesn't follow its parents'"
  where
    known = mapMaybe (`rankOf` index) (eventParents event)
    fits = eventRank event < maxRank && case known of
      [] -> True
      _ | length known == length (eventParents event) -> eventRank event == maximum known + 1
        | otherwise -> eventRank event > maximum known

-- | Create a new event after every head of its graph.
create :: GraphId -> PublicKey -> Int64 -> Content -> Index -> (EventId, BS.ByteString, Index)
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

-- | The events taken or made since 'withoutAdded', in that order.
added :: Index -> [(EventId, Event, BS.ByteString)]
added = reverse . recent

withoutAdded :: Index -> Index
withoutAdded index = index { recent = [] }

-- | Make the index of stored events, from their IDs, graphs, ranks, parents
-- and sizes, in any order.
restored :: [(EventId, GraphId, Word64, [EventId], Int)] -> Index
restored = foldl' (\index (i, g, rank, parents, size) -> addKeyed i g rank parents size index) emptyIndex

-- | Add an event, given its ID and the length of the bytes. The caller checks
-- that the index doesn't have it yet.
add :: EventId -> Event -> Int -> Index -> Index
add i event = addKeyed i (eventGraph event) (eventRank event) (eventParents event)

addKeyed :: EventId -> GraphId -> Word64 -> [EventId] -> Int -> Index -> Index
addKeyed i graph rank eventParents' size index = index
  { indexed = Map.insert k (Indexed g rank) (indexed index)
  , heads = Map.insert g heads' (heads index)
  , waiting = foldl' (\m p -> Map.insertWith Set.union p (Set.singleton k) m) (Map.delete k (waiting index)) absent
  , gaps = (if null absent then id else Map.insertWith Map.union g (Map.singleton k (Gap (Set.size (Set.fromList parents)) (Set.fromList absent))))
      (foldl' filled (gaps index) children)
  , lowest = Map.insertWith min g rank (lowest index)
  , count = count index + 1
  , byteCount = byteCount index + size
  }
  where
    k = eventKey i
    g = interned (graphKey graph) index
    parents = map eventKey eventParents'
    absent = filter (`Map.notMember` indexed index) parents
    children = Set.toList (Map.findWithDefault Set.empty k (waiting index))
    -- Remove this event from the missing parents of the child.
    filled m c = case Map.lookup c (indexed index) of
      Nothing -> m
      Just ci -> Map.update (nonEmpty . Map.update (stillMissing . (\gap -> gap { gapMissing = Set.delete k (gapMissing gap) })) c) (indexedGraph ci) m
    stillMissing gap = if Set.null (gapMissing gap) then Nothing else Just gap
    nonEmpty :: Map Key Gap -> Maybe (Map Key Gap)
    nonEmpty x = if Map.null x then Nothing else Just x
    -- Some event of this graph came first and listed this one as a parent.
    -- So this one isn't a head.
    referenced = any (maybe False ((== g) . indexedGraph) . (`Map.lookup` indexed index)) children
    kept = filter (`notElem` parents) (Map.findWithDefault [] g (heads index))
    heads' = if referenced then kept else kept ++ [k]

member :: EventId -> Index -> Bool
member i = Map.member (eventKey i) . indexed

rankOf :: EventId -> Index -> Maybe Word64
rankOf i = fmap indexedRank . Map.lookup (eventKey i) . indexed

graphOf :: EventId -> Index -> Maybe GraphId
graphOf i = fmap (GraphId . SBS.fromShort . indexedGraph) . Map.lookup (eventKey i) . indexed

graphs :: Index -> [GraphId]
graphs = map (GraphId . SBS.fromShort) . Map.keys . heads

headsOf :: GraphId -> Index -> [EventId]
headsOf g = map (EventId . SBS.fromShort) . Map.findWithDefault [] (graphKey g) . heads

allHeads :: Index -> [(GraphId, [EventId])]
allHeads = map (\(g, hs) -> (GraphId (SBS.fromShort g), map (EventId . SBS.fromShort) hs)) . Map.toList . heads

-- | Get the events with missing parents, and their ranks. Our history stops or
-- has a gap at these.
frontier :: GraphId -> Index -> [(EventId, Word64)]
frontier g index =
  [ (EventId (SBS.fromShort k), indexedRank e)
  | k <- Map.keys (Map.findWithDefault Map.empty (graphKey g) (gaps index))
  , Just e <- [Map.lookup k (indexed index)] ]

missing :: GraphId -> Index -> Set EventId
missing g = Set.map (EventId . SBS.fromShort) . Set.unions . map gapMissing . Map.elems . Map.findWithDefault Map.empty (graphKey g) . gaps

gapOf :: EventId -> Index -> Maybe Gap
gapOf i index = do
  e <- Map.lookup (eventKey i) (indexed index)
  Map.lookup (eventKey i) =<< Map.lookup (indexedGraph e) (gaps index)

-- | The parents we don't have of an event at a gap.
lacking :: EventId -> Index -> [EventId]
lacking i = maybe [] (map (EventId . SBS.fromShort) . Set.toAscList . gapMissing) . gapOf i

-- | Whether we have none of the parents of an event at a gap.
bare :: EventId -> Index -> Bool
bare i = maybe False (\gap -> Set.size (gapMissing gap) == gapParents gap) . gapOf i

lowestRank :: GraphId -> Index -> Maybe Word64
lowestRank g = Map.lookup (graphKey g) . lowest

indexedCount :: Index -> Int
indexedCount = count

-- | The size of all the events as they came.
indexedByteCount :: Index -> Int
indexedByteCount = byteCount
