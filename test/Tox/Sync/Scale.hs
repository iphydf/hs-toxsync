{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Deterministic behavioural and scale scenarios for 'Tox.Sync'.
--
-- Used both by 'Tox.Sync.ScaleSpec' (asserting hard invariants on small scales)
-- and by @//hs-toxsync/tools:sync-scale@ (printing full small/medium/large
-- wire-byte, round-trip, amplification, and timing metrics).
module Tox.Sync.Scale
  ( Tier (..)
  , Metrics (..)
  , ScenarioResult (..)
  , allScenarios
  , runScenario
  , formatTable
  ) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (intercalate, partition, sortOn)
import qualified Data.List             as List
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (fromMaybe)
import qualified Data.Set              as Set
import qualified Data.Text             as Text
import           Data.Word             (Word8)
import           GHC.Clock             (getMonotonicTimeNSec)
import           Numeric               (showFFloat)
import           System.Random         (mkStdGen, uniformR)

import qualified Tox.Share             as Share
import qualified Tox.Share.Info        as ShareInfo
import qualified Tox.Share.Packet      as SharePacket
import           Tox.Sync.Account      (accountOf)
import           Tox.Sync.Event
import           Tox.Sync.Fact
import           Tox.Sync.Frame        (frames, maxMessage)
import           Tox.Sync.Id
import           Tox.Sync.Protocol
import           Tox.Sync.Replica
import           Tox.Sync.Session      (answer, factBatches, readBatches,
                                        summary)
import           Tox.Sync.Setting      (Time, time, timeMillis)
import           Tox.Sync.Store
import qualified Tox.Sync.Wake         as Wake

data Tier = Small | Medium | Large
  deriving (Eq, Ord, Show, Enum, Bounded)

data Metrics = Metrics
  { mWireBytes  :: !Int
  , mFrames     :: !Int
  , mMaxMsg     :: !Int
  , mRounds     :: !Int
  , mMessages   :: !Int
  , mEventsSent :: !Int
  , mDupEvents  :: !Int
  , mHeadsMsgs  :: !Int
  , mPushes     :: !Int
  , mTimeMs     :: !Double
  } deriving (Eq, Show)

emptyMetrics :: Metrics
emptyMetrics = Metrics 0 0 0 0 0 0 0 0 0 0

data ScenarioResult = ScenarioResult
  { srName       :: !String
  , srTier       :: !Tier
  , srMetrics    :: !Metrics
  , srViolations :: ![String]
  } deriving (Eq, Show)

at :: Integral a => a -> Time
at = fromMaybe (error "Not a time") . time . fromIntegral

-- | Deterministic 32-byte key from a tag byte and index.
key32 :: Word8 -> Int -> BS.ByteString
key32 tag n = BS.pack (tag : fromIntegral (n `div` 256) : fromIntegral (n `mod` 256) : replicate 29 0)

pkOf :: Word8 -> Int -> PublicKey
pkOf tag n = PublicKey (key32 tag n)

homeKey :: PublicKey
homeKey = pkOf 0x01 0

accountG :: GraphId
accountG = accountGraph homeKey

friendG :: Int -> GraphId
friendG i = friendGraph homeKey (pkOf 0x10 i)

groupG :: Int -> GraphId
groupG i = chatGraph (GroupChat (key32 0x20 i))

deviceKey :: Int -> PublicKey
deviceKey i = pkOf 0x30 i

-- | Record wire/message statistics for a single 'SessionMessage'.
recordMsg :: Set.Set EventId -> Metrics -> SessionMessage -> (Set.Set EventId, Metrics)
recordMsg seen m msg = (seen', m')
  where
    raw = encodeMessage msg
    len = BS.length raw
    nFrames = length (frames raw)
    (sentCount, dupCount, seen') = case msg of
      Events es ->
        let step (s, d, acc) bs =
              let eid = eventIdOf bs
              in if Set.member eid acc
                   then (s + 1, d + 1, acc)
                   else (s + 1, d, Set.insert eid acc)
        in List.foldl' step (0, 0, seen) es
      _ -> (0, 0, seen)
    headsInc = case msg of
      Heads _ _ -> 1
      _         -> 0
    m' = m
      { mWireBytes = mWireBytes m + len
      , mFrames = mFrames m + nFrames
      , mMaxMsg = max (mMaxMsg m) len
      , mMessages = mMessages m + 1
      , mEventsSent = mEventsSent m + sentCount
      , mDupEvents = mDupEvents m + dupCount
      , mHeadsMsgs = mHeadsMsgs m + headsInc
      }

-- | Drive a home store and replica until quiet, collecting metrics and
-- checking per-session zero-amplification invariants.
converseMetrics
  :: Int
  -> EventStore
  -> Replica
  -> [SessionMessage]
  -> (Bool, EventStore, Replica, Metrics, [String])
converseMetrics maxRounds home0 replica0 start0 =
  go 0 home0 replica0 start0 Set.empty Set.empty Set.empty emptyMetrics []
  where
    go r home replica [] _ _ _ m errs = (True, home, replica, m { mRounds = r }, errs)
    go r home replica _ _ _ _ m errs
      | r >= maxRounds = (False, home, replica, m { mRounds = r }, "did not terminate within " <> show maxRounds <> " rounds" : errs)
    go r home replica toReplica seenEvs askedWant askedHist m errs =
      let (seen1, m1) = List.foldl' (\(s, acc) msg -> recordMsg s acc msg) (seenEvs, m) toReplica
          step (h, rep, next, sEv, aW, aH, accM, accE) msg =
            let (replies, rep') = received msg rep
                (sEv', accM') = List.foldl' (\(s, mm) rm -> recordMsg s mm rm) (sEv, accM) replies
                (aW', aH', accE') = checkAmplification aW aH accE replies
                (h', more) = List.foldl' reply (h, []) replies
            in (h', rep', next ++ more, sEv', aW', aH', accM', accE')
          reply (h, more) = \case
            Events es ->
              let stepE (st, wantIds) bs = case insert bs st of
                    Right (eid, st') ->
                      let absent = case lookupEvent eid st' of
                            Just ev -> filter (not . (`member` st')) (eventParents ev)
                            Nothing -> []
                      in (st', wantIds ++ absent)
                    Left _ -> (st, wantIds)
                  (h', missingAll) = List.foldl' stepE (h, []) es
                  more' = if null missingAll then more else more ++ [Want missingAll]
              in (h', more')
            other     -> (h, more ++ answer h other)
          (home', replica', next', seen2, aW2, aH2, m2, errs2) =
            List.foldl' step (home, replica, [], seen1, askedWant, askedHist, m1, errs) toReplica
      in go (r + 1) home' replica' next' seen2 aW2 aH2 m2 errs2

    -- Within a single session, Want for a missing event (not already in replica
    -- as a sentinel) and History for a frontier ID must not repeat.
    checkAmplification aW aH errs [] = (aW, aH, errs)
    checkAmplification aW aH errs (msg : rest) = case msg of
      History g before _ ->
        let keys = [(g, b) | b <- before]
            dups = filter (`Set.member` aH) keys
            errs' = if null dups then errs else ("repeated History for " <> show (length dups) <> " frontier IDs") : errs
        in checkAmplification aW (Set.union aH (Set.fromList keys)) errs' rest
      _ -> checkAmplification aW aH errs rest

-- | Build a home store with @nAccount@ account events and @nChats@ chats each
-- holding @msgsPerChat@ messages.
buildHome :: Int -> Int -> Int -> EventStore
buildHome nAccount nChats msgsPerChat = List.foldl' addChat withAccount [0 .. nChats - 1]
  where
    withAccount = List.foldl' addAccountEvent emptyStore [0 .. nAccount - 1]
    addAccountEvent st i =
      let c = case i `mod` 4 of
            0 -> FactContent AccountSubject (Name ("User " <> Text.pack (show i)))
            1 -> FactContent (FriendSubject (pkOf 0x10 (i `mod` max 1 nChats))) (Name ("Friend " <> Text.pack (show i)))
            2 -> ReadUpTo (friendG (i `mod` max 1 nChats)) (EventId (key32 0x40 i)) (fromIntegral i)
            _ -> FactContent AccountSubject (StatusMessage ("Status " <> Text.pack (show i)))
          (_, _, st') = create accountG homeKey (at (i + 1)) c st
      in st'
    addChat st cIdx =
      let g = friendG cIdx
          fPk = pkOf 0x10 cIdx
          step s mIdx =
            let author' = if even mIdx then homeKey else fPk
                msg = BS8.pack ("chat-" <> show cIdx <> "-msg-" <> show mIdx <> "-payload")
                content' = if even mIdx
                  then Send "Me" msg Normal
                  else Received Nothing "Friend" msg Normal
                (_, _, s') = create g author' (at (1000 + cIdx * 10000 + mIdx)) content' s
            in s'
      in List.foldl' step st [0 .. msgsPerChat - 1]

-- | Check message size ceiling invariant.
checkMaxMsg :: Metrics -> [String]
checkMaxMsg m
  | mMaxMsg m > maxMessage =
      ["max SessionMessage " <> show (mMaxMsg m) <> " bytes exceeds 1 MiB limit (" <> show maxMessage <> ")"]
  | otherwise = []

-- Scenarios

scFreshPair :: Tier -> (Metrics, [String])
scFreshPair tier =
  let (nAcct, nChats, nMsgs) = case tier of
        Small  -> (10, 5, 20)
        Medium -> (200, 40, 80)
        Large  -> (1000, 100, 100)
      home = buildHome nAcct nChats nMsgs
      rep0 = newReplica (deviceKey 1) homeKey emptyStore
      (ok, _, rep1, m, errs0) = converseMetrics 2000 home rep0 [hello, summary home]
      kept = fromMaybe emptyStore (replicaKept rep1)
      errs = errs0
        <> checkMaxMsg m
        <> ["replica not caughtUp" | ok && not (caughtUp rep1)]
        <> ["account state mismatch" | accountOf accountG home /= accountOf accountG kept]
        <> ["account event count mismatch" | countIn accountG home /= countIn accountG kept]
  in (m, errs)

scReconnectDelta :: Tier -> (Metrics, [String])
scReconnectDelta tier =
  let (nChats, nMsgs, delta) = case tier of
        Small  -> (10, 30, 5)
        Medium -> (50, 80, 20)
        Large  -> (200, 100, 50)
      home0 = buildHome 20 nChats nMsgs
      rep0 = newReplica (deviceKey 1) homeKey emptyStore
      (_, home1, rep1, _, _) = converseMetrics 2000 home0 rep0 [hello, summary home0]
      repOff = offline rep1
      -- Add `delta` new messages to chat 0 while offline.
      addNew s i =
        let (_, _, s') = create (friendG 0) (pkOf 0x10 0) (at (900000 + i)) (Received Nothing "Friend" (BS8.pack ("new-" <> show i)) Normal) s
        in s'
      home2 = List.foldl' addNew home1 [0 .. delta - 1]
      (ok, _, rep2, m, errs0) = converseMetrics 1000 home2 repOff [hello, summary home2]
      errs = errs0
        <> checkMaxMsg m
        <> ["replica not caughtUp" | ok && not (caughtUp rep2)]
        -- Delta reconnect must stay O(delta), not re-fetch already-stored history.
        <> ["excessive events on delta reconnect: " <> show (mEventsSent m) <> " for delta " <> show delta
           | mEventsSent m > delta + 5]
  in (m, errs)

scAccountGrowth :: Tier -> (Metrics, [String])
scAccountGrowth tier =
  let nAcct = case tier of
        Small  -> 50
        Medium -> 1000
        Large  -> 5000
      home = buildHome nAcct 2 5
      rep0 = newReplica (deviceKey 1) homeKey emptyStore
      (ok, _, rep1, m, errs0) = converseMetrics 2000 home rep0 [hello, summary home]
      kept = fromMaybe emptyStore (replicaKept rep1)
      errs = errs0
        <> checkMaxMsg m
        <> ["replica not caughtUp" | ok && not (caughtUp rep1)]
        <> ["account state mismatch" | accountOf accountG home /= accountOf accountG kept]
  in (m, errs)

scLargeFacts :: Tier -> (Metrics, [String])
scLargeFacts tier =
  let (nFriends, nGroups, peersPerGroup) = case tier of
        Small  -> (20, 3, 10)
        Medium -> (150, 20, 50)
        Large  -> (500, 50, 100)
      friendFacts = concat
        [ [ (FriendSubject k, Name ("Friend " <> Text.pack (show i)))
          , (FriendSubject k, StatusMessage ("Status message for friend " <> Text.pack (show i)))
          , (FriendSubject k, ConnectionValue Udp)
          , (FriendSubject k, Status Online)
          ]
        | i <- [0 .. nFriends - 1], let k = pkOf 0x10 i ]
      groupFacts = concat
        [ (ChatSubject (GroupChat gid), Topic ("Topic for group " <> Text.pack (show g)))
          : (ChatSubject (GroupChat gid), Joined True)
          : concat
              [ [ (PeerSubject (GroupChat gid) p, Present True)
                , (PeerSubject (GroupChat gid) p, Name ("Peer_" <> Text.pack (show g) <> "_" <> Text.pack (show j)))
                , (PeerSubject (GroupChat gid) p, RoleValue User)
                ]
              | j <- [0 .. peersPerGroup - 1], let p = pkOf 0x50 (g * 1000 + j) ]
        | g <- [0 .. nGroups - 1], let gid = key32 0x20 g ]
      allFs = friendFacts <> groupFacts
      factsMsgs = factBatches allFs True
      summaryMsg = Summary [(friendG i, HeadsDigest (key32 0x60 i)) | i <- [0 .. nFriends + nGroups - 1]]
      (_, m1) = recordMsg Set.empty emptyMetrics summaryMsg
      (_, m2) = List.foldl' (\(s, acc) msg -> recordMsg s acc msg) (Set.empty, m1) factsMsgs
      m = m2 { mRounds = 1 }
      errs = checkMaxMsg m
  in (m, errs)

scMultiDeviceMerge :: Tier -> (Metrics, [String])
scMultiDeviceMerge tier =
  let (nDevices, writesEach) = case tier of
        Small  -> (3, 5)
        Medium -> (5, 25)
        Large  -> (10, 50)
      g = friendG 0
      home0 = buildHome 5 1 10
      -- Initial sync of all devices.
      initDev i =
        let (_, _, r, _, _) = converseMetrics 500 home0 (newReplica (deviceKey i) homeKey emptyStore) [hello, summary home0]
        in offline r
      devs0 = map initDev [1 .. nDevices]
      -- Write `writesEach` offline events on every device concurrently.
      writeOffline (dIdx, r0) = List.foldl' step r0 [0 .. writesEach - 1]
        where
          step r w =
            let (_, _, _, r') = author g (at (50000 + dIdx * 1000 + w)) (Send ("Dev" <> Text.pack (show dIdx)) (BS8.pack ("d" <> show dIdx <> "-w" <> show w)) Normal) r
            in r'
      devs1 = map writeOffline (zip [1 ..] devs0)
      -- Sync every device with home twice so all devices converge on all writes.
      syncAll (h0, ds0, mAcc, eAcc) = List.foldl' one (h0, [], mAcc, eAcc) ds0
        where
          one (h, done, mA, eA) r =
            let (ok, h', r', mStep, eStep) = converseMetrics 1000 h (offline r) [hello, summary h]
                e' = eA <> eStep <> checkMaxMsg mStep <> ["not caughtUp" | ok && not (caughtUp r')]
            in (h', done ++ [r'], mergeMetrics mA mStep, e')
      (home1, devs2, m1, e1) = syncAll (home0, devs1, emptyMetrics, [])
      (home2, devs3, m2, e2) = syncAll (home1, devs2, m1, e1)
      homeOrder = map fst (displayOrder g home2)
      expectedCount = 10 + nDevices * writesEach
      errs = e2
        <> ["home count mismatch: got " <> show (countIn g home2) <> ", expected " <> show expectedCount | countIn g home2 /= expectedCount]
        <> [ "device " <> show i <> " displayOrder diverged"
           | (i, r) <- zip [1 :: Int ..] devs3
           , map fst (displayOrder g (fromMaybe emptyStore (replicaKept r))) /= homeOrder ]
  in (m2, errs)

scFlappingLink :: Tier -> (Metrics, [String])
scFlappingLink tier =
  let (nMsgs, burstLimit) = case tier of
        Small  -> (40, 3)
        Medium -> (200, 3)
        Large  -> (600, 4)
      home0 = buildHome 20 3 nMsgs
      rep0 = newReplica (deviceKey 1) homeKey emptyStore
      -- Run up to `burstLimit` rounds, then drop the link and reconnect until caughtUp.
      go disconnects home rep mAcc errsAcc
        | disconnects > 500 = (mAcc, "flapping link never caught up after 500 reconnects" : errsAcc)
        | otherwise =
            let (finished, home', rep', m1, e1) = converseMetrics burstLimit home (offline rep) [hello, summary home]
                m' = mergeMetrics mAcc m1
                -- Ignore "did not terminate within burstLimit" since we intentionally cut the link.
                eReal = filter (not . ("did not terminate" `isPrefixOfStr`)) e1
                errs' = errsAcc <> eReal <> checkMaxMsg m1
            in if finished && caughtUp rep'
                 then
                   let kept = fromMaybe emptyStore (replicaKept rep')
                       finalErrs = errs' <> ["account state mismatch after flap" | accountOf accountG home' /= accountOf accountG kept]
                   in (m', finalErrs)
                 else go (disconnects + 1) home' rep' m' errs'
  in go (0 :: Int) home0 rep0 emptyMetrics []
  where
    isPrefixOfStr [] _            = True
    isPrefixOfStr _ []            = False
    isPrefixOfStr (x : xs) (y : ys) = x == y && isPrefixOfStr xs ys

scWakeStorm :: Tier -> (Metrics, [String])
scWakeStorm tier =
  let (nDevices, nGroups, nEvents) = case tier of
        Small  -> (2, 3, 20)
        Medium -> (5, 15, 200)
        Large  -> (10, 50, 1000)
      devs = map deviceKey [1 .. nDevices]
      alerts0 = List.foldl' (\a d -> Wake.register d False a) (Wake.noAlerts homeKey) devs
      -- Build bursty events across groups (1 every 2 seconds) and inject occasional Failed push outcomes.
      step (st, al, totalPushes, maxEventsInPush, nowMs) i =
        let g = groupG (i `mod` nGroups)
            t = at nowMs
            (eid, _, st') = create g (pkOf 0x50 (i `mod` 10)) t (Received (Just (pkOf 0x50 (i `mod` 10))) "Peer" (BS8.pack ("burst-" <> show i)) Normal) st
            al1 = Wake.recorded st' eid Wake.Group t al
            (pushes, al2) = Wake.due t al1
            applyOutcome a (pIdx, p) =
              let outcome = if (i + pIdx) `mod` 7 == 0 then Wake.Failed Nothing else Wake.Accepted
              in Wake.sent p outcome t a
            al3 = List.foldl' applyOutcome al2 (zip [0 ..] pushes)
            maxEv = List.foldl' (\acc (Wake.Push _ _ es) -> max acc (length es)) maxEventsInPush pushes
        in (st', al3, totalPushes + length pushes, maxEv, nowMs + 2000)
      (_, alerts1, pushes1, maxEv1, endMs) = List.foldl' step (emptyStore, alerts0, 0, 0, 1000) [0 .. nEvents - 1]
      -- Drain remaining scheduled pushes up to +30 minutes.
      drain al pushes maxEv steps
        | steps > 5000 = (pushes, maxEv, ["wake drain exceeded 5000 steps"])
        | otherwise = case Wake.next al of
            Nothing -> (pushes, maxEv, [])
            Just nxt
              | timeMillis nxt > endMs + 1800000 -> (pushes, maxEv, [])
              | otherwise ->
                  let (ps, al1) = Wake.due nxt al
                      al2 = List.foldl' (\a p -> Wake.sent p Wake.Accepted nxt a) al1 ps
                      maxEv' = List.foldl' (\acc (Wake.Push _ _ es) -> max acc (length es)) maxEv ps
                  in drain al2 (pushes + length ps) maxEv' (steps + 1)
      (totalP, maxEvFinal, drainErrs) = drain alerts1 pushes1 maxEv1 (0 :: Int)
      m = emptyMetrics { mPushes = totalP, mRounds = nEvents }
      errs = drainErrs <> ["push exceeded maxAlerts (128): " <> show maxEvFinal | maxEvFinal > 128]
  in (m, errs)

mergeMetrics :: Metrics -> Metrics -> Metrics
mergeMetrics a b = Metrics
  { mWireBytes  = mWireBytes a + mWireBytes b
  , mFrames     = mFrames a + mFrames b
  , mMaxMsg     = max (mMaxMsg a) (mMaxMsg b)
  , mRounds     = mRounds a + mRounds b
  , mMessages   = mMessages a + mMessages b
  , mEventsSent = mEventsSent a + mEventsSent b
  , mDupEvents  = mDupEvents a + mDupEvents b
  , mHeadsMsgs  = mHeadsMsgs a + mHeadsMsgs b
  , mPushes     = mPushes a + mPushes b
  , mTimeMs     = mTimeMs a + mTimeMs b
  }

scDiamondDag :: Tier -> (Metrics, [String])
scDiamondDag tier =
  let depth = case tier of
        Small  -> 30
        Medium -> 150
        Large  -> 500
      g = friendG 0
      -- Build a chain of `depth` diamonds: root -> (L_i, R_i) -> M_i -> ...
      (rootId, _, st0) = create g homeKey (at (1 :: Int)) (Send "Me" "root" Normal) emptyStore
      addDiamond (prevId, st) i =
        let t = 2 + i * 3
            mk parentIds author' label =
              let rank = maybe 0 (+ 1) (List.foldl' (\acc p -> max acc (eventRank <$> lookupEvent p st)) Nothing parentIds)
                  ev = Event g author' parentIds rank (at t) (Send "Me" (BS8.pack label) Normal)
                  bs = encodeEvent ev
              in case insert bs st of
                   Right (eid, st') -> (eid, st')
                   Left err         -> error ("diamond insert failed: " <> err)
            (lId, st1) = mk [prevId] homeKey ("L" <> show i)
            -- Build the right branch from the same parent `prevId` against `st1`.
            rEv = Event g (deviceKey 1) [prevId] (maybe 1 (+ 1) (eventRank <$> lookupEvent prevId st1)) (at (t + 1)) (Send "Dev1" (BS8.pack ("R" <> show i)) Normal)
            (rId, st2) = either (\e -> error ("diamond R failed: " <> e)) id (insert (encodeEvent rEv) st1)
            mRank = 1 + max (maybe 0 eventRank (lookupEvent lId st2)) (maybe 0 eventRank (lookupEvent rId st2))
            mEv = Event g homeKey [lId, rId] mRank (at (t + 2)) (Send "Me" (BS8.pack ("M" <> show i)) Normal)
            (mId, st3) = either (\e -> error ("diamond M failed: " <> e)) id (insert (encodeEvent mEv) st2)
        in (mId, st3)
      (tipId, home) = List.foldl' addDiamond (rootId, st0) [0 .. depth - 1]
      expectedNodes = 1 + 3 * depth
      -- Verify `ancestors`, `reaches`, and `displayOrder` don't blow up exponentially.
      walked = ancestors [tipId] (expectedNodes + 10) home
      reachesRoot = reaches [tipId] rootId home
      ordered = displayOrder g home
      -- Also sync a fresh replica over the diamond DAG.
      rep0 = newReplica (deviceKey 1) homeKey emptyStore
      (ok, _, rep1, m, errs0) = converseMetrics 2000 home rep0 [hello, summary home]
      errs = errs0
        <> checkMaxMsg m
        <> ["replica not caughtUp" | ok && not (caughtUp rep1)]
        <> ["ancestors count mismatch: " <> show (length walked) | length walked /= expectedNodes - 1]
        <> ["tip does not reach root" | not reachesRoot]
        <> ["displayOrder count mismatch: " <> show (length ordered) | length ordered /= expectedNodes]
  in (m, errs)

scColdFold :: Tier -> (Metrics, [String])
scColdFold tier =
  let (nAcct, nChats, nMsgs) = case tier of
        Small  -> (200, 10, 80)    -- 1,000 events
        Medium -> (2000, 20, 400)  -- 10,000 events
        Large  -> (10000, 40, 1000) -- 50,000 events
      src = buildHome nAcct nChats nMsgs
      rawEvents = concat [ [b | i <- idsIn g src, Just b <- [eventBytes i src]] | g <- storeGraphs src ]
      totalBytes = sum (map BS.length rawEvents)
      -- Cold-load all raw events into an empty store, then fold AccountState & displayOrder.
      reloaded = List.foldl' (\s b -> either (const s) snd (insert b s)) emptyStore rawEvents
      acct = accountOf accountG reloaded
      chatOrders = sum [length (displayOrder (friendG c) reloaded) | c <- [0 .. nChats - 1]]
      expectedTotal = nAcct + nChats * nMsgs
      actualTotal = sum [countIn g reloaded | g <- storeGraphs reloaded]
      m = emptyMetrics { mWireBytes = totalBytes, mEventsSent = actualTotal, mRounds = 1 }
      errs = ["reloaded count mismatch: " <> show actualTotal <> " vs " <> show expectedTotal | actualTotal /= expectedTotal]
        <> ["account state mismatch on cold fold" | acct /= accountOf accountG src]
        <> ["chat displayOrder count mismatch" | chatOrders /= nChats * nMsgs]
  in (m, errs)

scShareSwarm :: Tier -> (Metrics, [String])
scShareSwarm tier =
  let (nDownloaders, fileBytes, lossRate) = case tier of
        Small  -> (3, 65536, 0.02 :: Double)
        Medium -> (8, 131072, 0.02)
        Large  -> (15, 262144, 0.02)
      chunkSz = 8192
      payload = BS.pack (take fileBytes (cycle [0 .. 250]))
      chunkAt n = BS.take chunkSz (BS.drop (n * chunkSz) payload)
      nChunks = (fileBytes + chunkSz - 1) `div` chunkSz
      info = ShareInfo.Info "scale.bin" (fromIntegral fileBytes) (fromIntegral chunkSz)
               (BS.concat [ShareInfo.sha1 (chunkAt n) | n <- [0 .. nChunks - 1]])
      peers = [0 .. nDownloaders] -- 0 is seeder, 1..nDownloaders are downloaders
      (s0, initOuts) = Share.share 1 info (Share.new 0 1369 (mkStdGen 1))
      initNodes = Map.fromList
        ((0, (s0, Map.empty :: Map.Map Int BS.ByteString, True))
        : [(p, (Share.new 0 1369 (mkStdGen (p + 10)), Map.empty, False)) | p <- [1 .. nDownloaders]])
      -- Simulation state tuple: (nodes, wire, rng, totalBytes, maxPkt, totalMsgs).
      sendPkt now from to chan pkt (ns, wire, g, tb, mp, tm) =
        let (r, g') = uniformR (0.0 :: Double, 1.0) g
            raw = SharePacket.encode pkt
            len = BS.length raw
        in if not (SharePacket.lossless pkt) && r < lossRate
             then (ns, wire, g', tb, mp, tm)
             else (ns, (now + 0.05, from, to, chan, raw) : wire, g', tb + len, max mp len, tm + 1)
      applyOut now p st o = case Map.lookup p (fst6 st) of
        Nothing -> st
        Just (sh, stored, fin) -> case o of
          Share.Send q pkt -> sendPkt now p q SharePacket.Private pkt st
          Share.SendAll pkt -> List.foldl' (\acc q -> sendPkt now p q SharePacket.Public pkt acc) st (filter (/= p) peers)
          Share.Shared q _ fid -> setNode p (Share.download q fid sh, stored, fin) st
          Share.Chunk _ c bs -> setNode p (sh, Map.insert c bs stored, fin) st
          Share.ChunkWanted q fid c ->
            let bs = if p == 0 then chunkAt c else Map.findWithDefault BS.empty c stored
            in stepPeer now p (Share.sendChunk now q fid c bs) st
          Share.Finished _ -> setNode p (sh, stored, True) st
          _ -> st
      fst6 (a, _, _, _, _, _) = a
      setNode p v (ns, w, g, tb, mp, tm) = (Map.insert p v ns, w, g, tb, mp, tm)
      stepPeer now p f st = case Map.lookup p (fst6 st) of
        Nothing -> st
        Just (sh, stored, fin) ->
          let (sh', outs) = f sh
          in List.foldl' (applyOut now p) (setNode p (sh', stored, fin) st) outs
      stStart = List.foldl' (applyOut (0 :: Double) 0) (initNodes, [], mkStdGen 3, 0, 0, 0) initOuts
      allDone ns = all (\p -> maybe False (\(_, _, f) -> f) (Map.lookup p ns)) [1 .. nDownloaders]
      sim now ticks st@(ns, wire, g, tb, mp, tm)
        | now > 60 || allDone ns = (ticks, st)
        | otherwise =
            let (due, later) = partition (\(t, _, _, _, _) -> t <= now) wire
                st1 = List.foldl' (\acc (_, q, s, ch, bs) -> stepPeer now s (Share.receive now q ch bs) acc)
                             (ns, later, g, tb, mp, tm) (sortOn (\(t, _, _, _, _) -> t) due)
                st2 = List.foldl' (\acc s -> stepPeer now s (Share.tick now) acc) st1 peers
            in sim (now + 0.01) (ticks + 1) st2
      (ticks', (finalNodes, _, _, totalB, maxPkt, totalMsgs)) = sim 0 (0 :: Int) stStart
      m = emptyMetrics { mWireBytes = totalB, mMaxMsg = maxPkt, mRounds = ticks', mMessages = totalMsgs }
      badPeers =
        [ p
        | p <- [1 .. nDownloaders]
        , case Map.lookup p finalNodes of
            Just (_, stored, fin) -> not fin || BS.concat (Map.elems stored) /= payload
            Nothing               -> True ]
      errs = ["peers failed to complete swarm: " <> show badPeers | not (null badPeers)]
  in (m, errs)

-- | Model a realistic account (608 account events, 31 chats, 31 Read markers)
-- after moving read_up_to out of $account.
scReadSync :: Tier -> (Metrics, [String])
scReadSync tier =
  let (nAcct, nChats, nMsgs) = case tier of
        Small  -> (60, 10, 20)
        Medium -> (300, 20, 60)
        Large  -> (608, 31, 80) -- matches real toxxi log shape after read_up_to extraction
      home = buildHome nAcct nChats nMsgs
      readEntries =
        [ ReadMark g (fromIntegral (nMsgs - 1)) h
        | c <- [0 .. nChats - 1]
        , let g = friendG c
        , h : _ <- [headsOf g home] ]
      rep0 = newReplica (deviceKey 1) homeKey emptyStore
      start = hello : summary home : readBatches readEntries
      (ok, _, rep1, m, errs0) = converseMetrics 2000 home rep0 start
      errs = errs0
        <> checkMaxMsg m
        <> ["replica not caughtUp" | ok && not (caughtUp rep1)]
        <> ["replicaRead count mismatch" | Map.size (replicaRead rep1) /= nChats]
  in (m, errs)

allScenarios :: [(String, Tier -> (Metrics, [String]))]
allScenarios =
  [ ("fresh-pair", scFreshPair)
  , ("reconnect-delta", scReconnectDelta)
  , ("account-growth", scAccountGrowth)
  , ("large-facts", scLargeFacts)
  , ("multi-device-merge", scMultiDeviceMerge)
  , ("flapping-link", scFlappingLink)
  , ("wake-storm", scWakeStorm)
  , ("diamond-dag", scDiamondDag)
  , ("cold-fold", scColdFold)
  , ("share-swarm", scShareSwarm)
  , ("read-sync", scReadSync)
  ]

runScenario :: String -> (Tier -> (Metrics, [String])) -> Tier -> IO ScenarioResult
runScenario name fn tier = do
  t0 <- getMonotonicTimeNSec
  let (m, errs) = fn tier
  -- We just force evaluation of metrics and violations before stopping the clock.
  t1 <- (mWireBytes m + mPushes m + length errs) `seq` getMonotonicTimeNSec
  let ms = fromIntegral (t1 - t0) / 1e6
  pure (ScenarioResult name tier (m { mTimeMs = ms }) errs)

formatTable :: [ScenarioResult] -> String
formatTable results = unlines (header : sep : map row results)
  where
    header = "| scenario | tier | wire_bytes | max_msg | rounds | msgs | events | dups | heads | pushes | time_ms | status |"
    sep    = "| --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- |"
    row r =
      let m = srMetrics r
          st = if null (srViolations r) then "OK" else "FAIL: " <> intercalate "; " (srViolations r)
      in "| " <> intercalate " | "
          [ srName r
          , show (srTier r)
          , show (mWireBytes m)
          , show (mMaxMsg m)
          , show (mRounds m)
          , show (mMessages m)
          , show (mEventsSent m)
          , show (mDupEvents m)
          , show (mHeadsMsgs m)
          , show (mPushes m)
          , showFFloat (Just 1) (mTimeMs m) ""
          , st
          ] <> " |"
