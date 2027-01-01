{-# LANGUAGE StrictData #-}
-- | Replica state machine for a linked device syncing an account from its home.
module Tox.Sync.Replica
  ( Replica (..)
  , newReplica
  , restoredReplica
  , historyPage
  , offline
  , author
  , markRead
  , received
  , older
  , caughtUp
  ) where

import qualified Data.ByteString   as BS
import           Data.List         (nub, partition, sortOn)
import           Data.Map.Strict   (Map)
import qualified Data.Map.Strict   as Map
import           Data.Maybe        (mapMaybe)
import           Data.Ord          (Down (..))
import           Data.Set          (Set)
import qualified Data.Set          as Set
import           Data.Word         (Word64)
import           Tox.Sync.Setting  (Time)

import           Tox.Sync.Event
import           Tox.Sync.Fact
import           Tox.Sync.Id
import qualified Tox.Sync.Index    as Index
import           Tox.Sync.Protocol
import           Tox.Sync.Session
import           Tox.Sync.Store

-- | Default page size for fetching conversation history. We start from the
-- latest events and fetch older pages on demand.
historyPage :: Word64
historyPage = 50

data Replica = Replica
  { replicaDevice   :: PublicKey
  , replicaAccount  :: GraphId
  , replicaKept     :: Maybe EventStore
    -- ^ In-memory event store used in tests. Applications persist events on
    -- disk and load them on demand.
  , replicaIndex    :: Index.Index
  , replicaSession  :: Bool
  , replicaFeatures :: Features
    -- ^ Feature bitmask from the latest 'Hello' message (0 before handshake).
  , replicaPaged    :: Set GraphId
    -- ^ Conversations for which we have already requested the initial page in
    -- this session.
  , replicaAsking   :: Map GraphId EventId
    -- ^ Graphs with an in-flight request, mapped to the sentinel event ID that
    -- marks the end of the home reply.
  , replicaBelow    :: Set EventId
    -- ^ Events for which we already requested ancestors in this session.
  , replicaWanted   :: Set EventId
    -- ^ Missing parent IDs already requested via 'Want' in this session.
  , replicaLive     :: Facts
  , replicaRead     :: Map GraphId (Word64, EventId)
    -- ^ Highest read @(rank, event)@ per conversation, merged by 'max'.
  , replicaSent     :: Map GraphId HeadsDigest
    -- ^ Graph digests sent in our 'Summary' for this session.
  , replicaBehind   :: Maybe Behind
    -- ^ Missing graphs and heads remaining from the home 'Summary' ('Nothing'
    -- before receiving a 'Summary').
  }

-- | Graphs and heads still missing relative to the home at session start.
data Behind = Behind
  { behindGraphs :: Set GraphId
    -- ^ Graphs that had a different digest in the home 'Summary'. We remove a
    -- graph once the home sends 'Heads' for it.
  , behindHeads  :: Set EventId
    -- ^ Head IDs advertised by the home that we still need to fetch.
  }

-- | Create a replica backed by an in-memory 'EventStore'.
newReplica :: PublicKey -> PublicKey -> EventStore -> Replica
newReplica device home store = Replica device (accountGraph home) (Just store) (indexOf store) False mempty Set.empty Map.empty Set.empty Set.empty noFacts Map.empty Map.empty Nothing

-- | Restore a replica from an existing 'Index.Index' backed by external
-- storage.
restoredReplica :: PublicKey -> PublicKey -> Index.Index -> Replica
restoredReplica device home index = Replica device (accountGraph home) Nothing index False mempty Set.empty Map.empty Set.empty Set.empty noFacts Map.empty Map.empty Nothing

-- | Build an 'Index.Index' from an in-memory 'EventStore'.
indexOf :: EventStore -> Index.Index
indexOf store = Index.restored
  [(i, eventGraph e, eventRank e, maybe 0 BS.length (eventBytes i store)) | (i, e) <- events]
  [(i, p) | (i, e) <- events, p <- eventParents e]
  where events = concatMap (`byRank` store) (storeGraphs store)

offline :: Replica -> Replica
offline r = (forgetful r) { replicaSession = False }

-- | Clear per-session tracking state. This is called when starting or ending a
-- session.
forgetful :: Replica -> Replica
forgetful r = r
  { replicaPaged = Set.empty, replicaAsking = Map.empty, replicaBelow = Set.empty, replicaWanted = Set.empty
  , replicaSent = Map.empty, replicaBehind = Nothing }

-- | Check whether we have caught up with the home 'Summary' and have no
-- pending requests. This returns 'False' outside a session or before the first
-- 'Summary' arrives.
caughtUp :: Replica -> Bool
caughtUp r = replicaSession r && Map.null (replicaAsking r) && maybe False done (replicaBehind r)
  where done b = Set.null (behindGraphs b) && Set.null (behindHeads b)

-- | Author a new event from this device and return any 'Events' message to
-- send to the home. Outside a session no messages are sent, because the next
-- session summary will reconcile any new events.
author :: GraphId -> Time -> Content -> Replica -> (EventId, BS.ByteString, [SessionMessage], Replica)
author g time c r = (i, bytes, [Events [bytes] | replicaSession r], r { replicaKept = kept, replicaIndex = index })
  where
    (i, bytes, index) = Index.create g (replicaDevice r) time c (replicaIndex r)
    kept = (\store -> either (const store) snd (insert bytes store)) <$> replicaKept r

-- | Advance the local read position for a conversation and return any 'Read'
-- message to send to the home. This does nothing if the new position is not
-- strictly newer than the current one.
markRead :: GraphId -> Word64 -> EventId -> Replica -> ([SessionMessage], Replica)
markRead g rank eid r = case mergeRead [ReadMark g rank eid] (replicaRead r) of
  ([], _)      -> ([], r)
  (adv, read') -> ([Read adv | replicaSession r], r { replicaRead = read' })

-- | Process a message from the home and return our replies. Because these
-- replies confirm receipt, callers must persist new events before sending them.
received :: SessionMessage -> Replica -> ([SessionMessage], Replica)
received message r = case message of
  Hello _ features
    | syncsAccounts features ->
        -- Resume filling any remaining gaps (e.g. if a previous session ended
        -- mid-sync). We might already hold the home heads, in which case
        -- summary comparison alone would not trigger a request.
        let heads = Index.allHeads (replicaIndex r)
            sent = Map.fromList [(g, headsDigest hs) | (g, hs) <- heads]
            readMsgs = readBatches [ReadMark g rank eid | (g, (rank, eid)) <- Map.toList (replicaRead r)]
            (asked, r') = foldl gapIn ([], (forgetful r) { replicaSession = True, replicaFeatures = features, replicaSent = sent }) (Index.graphs (replicaIndex r))
            gapIn (acc, s) g = let (out, s') = forGraph g False s in (acc ++ out, s')
        in (summaryOf heads : readMsgs ++ asked, r')
    | otherwise -> ([], (forgetful r) { replicaSession = False, replicaFeatures = features })
  _ | not (replicaSession r) -> ([], r)
  Events events -> addEvents events r
  Facts facts everything ->
    ([], r { replicaLive = updateFacts facts (if everything then noFacts else replicaLive r) })
  Read entries ->
    let (_, read') = mergeRead entries (replicaRead r)
    in ([], r { replicaRead = read' })
  -- The home will reply to our 'Summary' with 'Heads' for differing graphs.
  Summary theirs ->
    let differing = Set.fromList [g | (g, d) <- theirs, Map.lookup g (replicaSent r) /= Just d]
    in (answered, r { replicaBehind = Just (Behind differing Set.empty) })
  Heads g hs ->
    let behind b = b { behindGraphs = Set.delete g (behindGraphs b)
                     , behindHeads = Set.union (behindHeads b) (Set.fromList (filter (not . (`Index.member` replicaIndex r)) hs)) }
    in (answered, r { replicaBehind = behind <$> replicaBehind r })
  _ | Just _ <- reading message -> (maybe [] (`answer` message) (replicaKept r), r)
    | otherwise -> (answered, r)
  where
    answered = headsAnswer (Index.allHeads (replicaIndex r)) (`Index.member` replicaIndex r) message

-- | Request the next older history page for a conversation. The reply will
-- arrive as 'Events'. If no session is active, no frontier remains, or the
-- frontier was already queried, this returns nothing.
older :: GraphId -> Replica -> ([SessionMessage], Replica)
older g r
  | replicaSession r && Map.notMember g (replicaAsking r) && any (`Set.notMember` replicaBelow r) ids = history g ids historyPage r
  | otherwise = ([], r)
  where ids = map fst (Index.frontier g (replicaIndex r))

-- | Request ancestors of the given events.
history :: GraphId -> [EventId] -> Word64 -> Replica -> ([SessionMessage], Replica)
history g ids limit r = asking g ids [History g ids limit] r { replicaBelow = Set.union (Set.fromList ids) (replicaBelow r) }

-- | Send graph requests followed by a sentinel 'Want' for the highest-ranked
-- event already in our index. Because the home processes requests in order,
-- receiving that sentinel event tells us all preceding replies have finished.
-- Until then we avoid issuing further requests for this graph.
asking :: GraphId -> [EventId] -> [SessionMessage] -> Replica -> ([SessionMessage], Replica)
asking g ids messages r = case sortOn Down [(rank, i) | i <- ids, Just rank <- [Index.rankOf i (replicaIndex r)]] of
  []           -> ([], r)
  (_, end) : _ -> (messages ++ [Want [end]], r { replicaAsking = Map.insert g end (replicaAsking r) })

addEvents :: [BS.ByteString] -> Replica -> ([SessionMessage], Replica)
addEvents events r0 = (concat replies, r2)
  where
    -- Collect affected graphs, including those for already-known events.
    (came, grew, index) = foldl take' ([], Set.empty, replicaIndex r0) events
    take' (gs, grown, x) bytes = case Index.graphOf (eventIdOf bytes) x of
      Just g -> (g : gs, grown, x)
      Nothing -> case Index.insert bytes x of
        Right (_, Just e, x') -> (eventGraph e : gs, Set.insert (eventGraph e) grown, x')
        _ -> (gs, grown, x)
    kept = (\store -> foldl (\s bytes -> either (const s) snd (insert bytes s)) store events) <$> replicaKept r0
    ended = Set.fromList (map eventIdOf events)
    held b = b { behindHeads = Set.filter (not . (`Index.member` index)) (behindHeads b) }
    r1 = r0 { replicaKept = kept, replicaIndex = index, replicaAsking = Map.filter (`Set.notMember` ended) (replicaAsking r0)
            , replicaBehind = held <$> replicaBehind r0 }
    (replies, r2) = foldl step ([], r1) (nub came)
    -- Send 'Heads' to confirm received events so the home won't push them.
    step (acc, r) g =
      let (out, r') = forGraph g (Set.member g grew) r
      in (acc ++ [Heads g (Index.headsOf g (replicaIndex r)) : out], r')

-- | Compute the next sync requests for a graph after receiving events.
--
-- If an event is missing all of its parents, we send a single 'History'
-- request so the home can walk back through ancestors we do not have. If an
-- event already has some parents locally, walking history would re-send known
-- events, so we request the missing parents individually with 'Want' instead.
forGraph :: GraphId -> Bool -> Replica -> ([SessionMessage], Replica)
forGraph g grown r
  | Map.member g (replicaAsking r) = ([], r)
  | otherwise = case gap g r of
      Just ids
        | null parents -> history g new limit r
        | otherwise -> asking g byId (want parents) r { replicaWanted = Set.union (Set.fromList parents) (replicaWanted r) }
        where
          lacks i = Index.lacking i index
          (new, rest) = partition (\i -> Index.bare i index && Set.notMember i (replicaBelow r)) ids
          byId = filter (any (`Set.notMember` replicaWanted r) . lacks) rest
          parents = Set.toAscList (Set.fromList (filter (`Set.notMember` replicaWanted r) (concatMap lacks byId)))
          newRanks = mapMaybe (`Index.rankOf` index) new
          belowRanks = case newRanks of
            [] -> []
            _  -> [rk | h <- Index.headsOf g index, Just rk <- [Index.rankOf h index], rk < minimum newRanks]
          limit = case (newRanks, belowRanks) of
            (_ : _, _ : _)
              | maximum newRanks > maximum belowRanks + 1 ->
                  min maxHistory (maximum newRanks - maximum belowRanks - 1)
            _ -> maxHistory
      Nothing
        | grown && g /= replicaAccount r && not (Set.member g (replicaPaged r))
          && not (Map.member g (replicaSent r)) && not (null (Index.frontier g index)) ->
            history g (Index.headsOf g index) historyPage r { replicaPaged = Set.insert g (replicaPaged r) }
        | otherwise -> ([], r)
  where index = replicaIndex r

-- | Return frontier events that should trigger gap-filling requests. For the
-- account graph this includes all frontier events; for conversations it only
-- includes events above our oldest known rank.
gap :: GraphId -> Replica -> Maybe [EventId]
gap g r = if null ids then Nothing else Just ids
  where
    index = replicaIndex r
    oldest
      | g == replicaAccount r = Nothing
      | otherwise = Index.lowestRank g index
    ids = [i | (i, rank) <- Index.frontier g index, maybe True (rank >) oldest]
