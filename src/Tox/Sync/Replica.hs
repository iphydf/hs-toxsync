{-# LANGUAGE StrictData #-}
-- | A copy of an account on a device whose home runs it on Tox.
module Tox.Sync.Replica
  ( Replica (..)
  , newReplica
  , restoredReplica
  , historyPage
  , offline
  , author
  , received
  , older
  , caughtUp
  ) where

import qualified Data.ByteString   as BS
import           Data.List         (nub, partition, sortOn)
import           Data.Map.Strict   (Map)
import qualified Data.Map.Strict   as Map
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

-- | We start conversations from their latest events, and ask for older ones
-- when wanted.
historyPage :: Word64
historyPage = 50

data Replica = Replica
  { replicaDevice   :: PublicKey
  , replicaAccount  :: GraphId
  , replicaKept     :: Maybe EventStore
    -- ^ All events, but only in a replica made from a store, which tests do.
    -- Apps keep the events in storage and read them from there.
  , replicaIndex    :: Index.Index
  , replicaSession  :: Bool
  , replicaFeatures :: Features
    -- ^ The features of the last 'Hello' from the home, or 0 before one came.
  , replicaPaged    :: Set GraphId
    -- ^ Conversations we asked for the latest page of in this session.
  , replicaAsking   :: Map GraphId EventId
    -- ^ The graphs that the home is still answering us about, and the event
    -- that ends each answer.
  , replicaBelow    :: Set EventId
    -- ^ Events we asked the ancestors of in this session.
  , replicaWanted   :: Set EventId
    -- ^ The parents we asked for by ID in this session.
  , replicaLive     :: Facts
  , replicaSent     :: Map GraphId HeadsDigest
    -- ^ Graph digests from the 'Summary' we sent in this session.
  , replicaBehind   :: Maybe Behind
    -- ^ Graphs and heads still missing since the home 'Summary' ('Nothing'
    -- before we receive one).
  }

-- | Graphs and heads we still need to match the home at session start.
data Behind = Behind
  { behindGraphs :: Set GraphId
    -- ^ Graphs with a different digest in the home 'Summary'. We remove a graph
    -- once the home sends 'Heads' for it.
  , behindHeads  :: Set EventId
    -- ^ Heads reported by the home that we don't have yet.
  }

-- | Make a replica from our key and the key of the home.
newReplica :: PublicKey -> PublicKey -> EventStore -> Replica
newReplica device home store = Replica device (accountGraph home) (Just store) (indexOf store) False mempty Set.empty Map.empty Set.empty Set.empty noFacts Map.empty Nothing

-- | Make a replica from our key, the key of the home and the index of the
-- events in storage.
restoredReplica :: PublicKey -> PublicKey -> Index.Index -> Replica
restoredReplica device home index = Replica device (accountGraph home) Nothing index False mempty Set.empty Map.empty Set.empty Set.empty noFacts Map.empty Nothing

-- | Make the index of a store's events.
indexOf :: EventStore -> Index.Index
indexOf store = Index.restored
  [(i, eventGraph e, eventRank e, maybe 0 BS.length (eventBytes i store)) | (i, e) <- events]
  [(i, p) | (i, e) <- events, p <- eventParents e]
  where events = concatMap (`byRank` store) (storeGraphs store)

offline :: Replica -> Replica
offline r = (forgetful r) { replicaSession = False }

-- | Forget what we asked the home. A new session starts with this.
forgetful :: Replica -> Replica
forgetful r = r
  { replicaPaged = Set.empty, replicaAsking = Map.empty, replicaBelow = Set.empty, replicaWanted = Set.empty
  , replicaSent = Map.empty, replicaBehind = Nothing }

-- | Check whether we have caught up with the home 'Summary' and have no
-- pending requests. Returns 'False' outside a session or before the first
-- 'Summary' arrives.
caughtUp :: Replica -> Bool
caughtUp r = replicaSession r && Map.null (replicaAsking r) && maybe False done (replicaBehind r)
  where done b = Set.null (behindGraphs b) && Set.null (behindHeads b)

-- | Create a new event by us, and get what to send the home for it. Nothing
-- goes out outside a session, because the next session's summaries catch up.
author :: GraphId -> Time -> Content -> Replica -> (EventId, BS.ByteString, [SessionMessage], Replica)
author g time c r = (i, bytes, [Events [bytes] | replicaSession r], r { replicaKept = kept, replicaIndex = index })
  where
    (i, bytes, index) = Index.create g (replicaDevice r) time c (replicaIndex r)
    kept = (\store -> either (const store) snd (insert bytes store)) <$> replicaKept r

-- | Process a message from the home and return our replies. Because the replies
-- confirm received events, only send them after saving the events.
received :: SessionMessage -> Replica -> ([SessionMessage], Replica)
received message r = case message of
  Hello _ features
    | syncsAccounts features ->
        -- Ask again about the gaps from before, for example after we
        -- stopped in the middle of catching up. We may hold the home's heads
        -- already, and then nothing else in the session would make us ask.
        let heads = Index.allHeads (replicaIndex r)
            sent = Map.fromList [(g, headsDigest hs) | (g, hs) <- heads]
            (asked, r') = foldl gapIn ([], (forgetful r) { replicaSession = True, replicaFeatures = features, replicaSent = sent }) (Index.graphs (replicaIndex r))
            gapIn (acc, s) g = let (out, s') = forGraph g False s in (acc ++ out, s')
        in (summaryOf heads : asked, r')
    | otherwise -> ([], (forgetful r) { replicaSession = False, replicaFeatures = features })
  _ | not (replicaSession r) -> ([], r)
  Events events -> addEvents events r
  Facts facts everything ->
    ([], r { replicaLive = updateFacts facts (if everything then noFacts else replicaLive r) })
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

-- | Ask for the page before the oldest events we have of a conversation.
-- Its answer comes as 'Events'. Nothing outside a session, once we have it
-- all, or while the home is still answering us about the conversation. Also
-- nothing if the last page we asked for brought no older events.
older :: GraphId -> Replica -> ([SessionMessage], Replica)
older g r
  | replicaSession r && Map.notMember g (replicaAsking r) && any (`Set.notMember` replicaBelow r) ids = history g ids historyPage r
  | otherwise = ([], r)
  where ids = map fst (Index.frontier g (replicaIndex r))

-- | Ask for the ancestors of these events.
history :: GraphId -> [EventId] -> Word64 -> Replica -> ([SessionMessage], Replica)
history g ids limit r = asking g ids [History g ids limit] r { replicaBelow = Set.union (Set.fromList ids) (replicaBelow r) }

-- | Ask the home about these events of a graph. The home answers in the
-- order we ask. So we ask for the newest of the events last, which we have:
-- when it comes, the answers before it are complete. Until then we ask
-- nothing else about the graph, because an answer may still bring it.
asking :: GraphId -> [EventId] -> [SessionMessage] -> Replica -> ([SessionMessage], Replica)
asking g ids messages r = case sortOn Down [(rank, i) | i <- ids, Just rank <- [Index.rankOf i (replicaIndex r)]] of
  []           -> ([], r)
  (_, end) : _ -> (messages ++ [Want [end]], r { replicaAsking = Map.insert g end (replicaAsking r) })

addEvents :: [BS.ByteString] -> Replica -> ([SessionMessage], Replica)
addEvents events r0 = (concat replies, r2)
  where
    -- Graphs of what came, also for events we had already.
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

-- | Get the next requests for a graph that events came for.
--
-- An event with none of its parents starts a 'History', once. The home
-- walks back from the parents, and we have none of them. From an event with
-- some of its parents it would walk through the ones we have again. So we
-- ask for the missing parents of those by ID first, once, and for the
-- parents that a 'History' didn't bring.
forGraph :: GraphId -> Bool -> Replica -> ([SessionMessage], Replica)
forGraph g grown r
  | Map.member g (replicaAsking r) = ([], r)
  | otherwise = case gap g r of
      Just ids
        | null parents -> history g new maxHistory r
        | otherwise -> asking g byId (want parents) r { replicaWanted = Set.union (Set.fromList parents) (replicaWanted r) }
        where
          lacks i = Index.lacking i index
          (new, rest) = partition (\i -> Index.bare i index && Set.notMember i (replicaBelow r)) ids
          byId = filter (any (`Set.notMember` replicaWanted r) . lacks) rest
          parents = Set.toAscList (Set.fromList (filter (`Set.notMember` replicaWanted r) (concatMap lacks byId)))
      Nothing
        | grown && g /= replicaAccount r && not (Set.member g (replicaPaged r)) ->
            history g (Index.headsOf g index) historyPage r { replicaPaged = Set.insert g (replicaPaged r) }
        | otherwise -> ([], r)
  where index = replicaIndex r

-- | Get the events to ask for ancestors of while a graph has a gap. For the
-- account graph, these are all events. For a conversation, these are the
-- events above the oldest one we have.
gap :: GraphId -> Replica -> Maybe [EventId]
gap g r = if null ids then Nothing else Just ids
  where
    index = replicaIndex r
    oldest
      | g == replicaAccount r = Nothing
      | otherwise = Index.lowestRank g index
    ids = [i | (i, rank) <- Index.frontier g index, maybe True (rank >) oldest]
