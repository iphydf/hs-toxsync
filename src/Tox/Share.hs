{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Group file sharing over the NGC extensions. This module wires
-- "Tox.Share.Transfer" and "Tox.Share.Swarm" together: callers feed in group
-- custom packets and the current time, and send out the resulting outputs.
module Tox.Share
  ( Share
  , Output (..)
  , new
  , receive
  , tick
  , download
  , learn
  , fetch
  , pause
  , lost
  , prioritise
  , readFrom
  , stats
  , busy
  , share
  , seed
  , found
  , sendChunk
  , requestHistory
  , answerHistory
  , joined
  , leave
  ) where

import qualified Data.ByteString    as BS
import qualified Data.Map.Strict    as Map
import           Data.Word          (Word32, Word64)
import           System.Random      (StdGen, mkStdGen, uniform)

import qualified Tox.Share.History  as History
import           Tox.Share.History  (Entry, Range)
import qualified Tox.Share.Info     as Info
import           Tox.Share.Info     (Info)
import qualified Tox.Share.Packet   as Packet
import           Tox.Share.Packet   (Channel, FileKind, Packet (..), TransferId,
                                     historyRange, sha1Chunk, sha1Info)
import qualified Tox.Share.Stats    as Stats
import           Tox.Share.Stats    (Stats, Tally)
import qualified Tox.Share.Swarm    as Swarm
import           Tox.Share.Swarm    (FileId, Priority, Swarm)
import qualified Tox.Share.Transfer as Transfer
import           Tox.Share.Transfer (Transfers)

type Seconds = Double

data Share p = Share
  { transfers  :: Transfers p
  , swarm      :: Swarm p
  , askedLogs  :: Map.Map p [Range]
  , logs       :: Map.Map (p, TransferId) [BS.ByteString]
  , wantedLogs :: Map.Map p (Seconds, Maybe Range)
    -- ^ Timestamp of the last 'HistoryWanted' event emitted for each peer and
    -- any newer request deferred until 'logGap' elapses.
  , outgoing   :: Map.Map (p, TransferId) FileId
    -- ^ This maps active outgoing chunk transfers to their file ID.
  , tally      :: Tally
  }

data Output p
  = Send p Packet
    -- ^ Send as a private custom packet (lossless unless 'Packet.lossless'
    -- returns 'False').
  | SendAll Packet
    -- ^ Send as a public lossless custom packet.
  | Shared p Word32 FileId
    -- ^ A peer announced a shared file in the group under this message ID. Use
    -- 'download' to fetch it.
  | Learned FileId Info
  | Chunk FileId Int BS.ByteString
    -- ^ A verified chunk to write at @index * chunkSize@. If writing fails,
    -- call 'lost' to pause the file.
  | ChunkWanted p FileId Int
    -- ^ A peer requested a chunk we have. Call 'sendChunk' to reply.
  | FileWanted p FileId
    -- ^ A peer requested an unknown file. Call 'found' if we can seed it.
  | Finished FileId
  | HistoryWanted p Range
    -- ^ A peer requested group messages in this time range. Call
    -- 'answerHistory' to reply. Other clients usually omit messages from before
    -- the peer first joined.
  | History p [Entry]
    -- ^ Group messages returned by a peer for a requested range, newest first.
  deriving (Eq, Show)

type Step p = (Share p, [Output p])

-- | Create a new 'Share' state for a maximum lossy packet payload (largest
-- custom lossy packet minus 4 bytes).
new :: Seconds -> Int -> StdGen -> Share p
new now size g = Share (Transfer.new now size g1) (Swarm.empty (mkStdGen k)) Map.empty Map.empty Map.empty Map.empty Stats.empty
  where (k, g1) = uniform g

-- | Process a custom packet from a peer. This ignores packets for other
-- protocols.
receive :: Ord p => Seconds -> p -> Channel -> BS.ByteString -> Share p -> Step p
receive now p channel bytes s = case Packet.decode channel bytes of
  Nothing -> (s, [])
  Just (Request kind ident) | kind == historyRange -> maybe (s, []) (\r -> wantLog now p r s) (History.decodeRange ident)
  Just packet ->
    let (sw, heardOuts) = Swarm.heard p packet (swarm s)
        (s2, transferOuts) = fromTransfer now (Transfer.receive now p packet (transfers s { swarm = sw })) s { swarm = sw }
        outs = map fromSwarm heardOuts <> transferOuts
        shared = [Shared p m fid | Message m kind fid <- [packet], kind == sha1Info]
          <> [FileWanted p fid | Just fid <- [Swarm.unknown packet (swarm s)]]
    in case Swarm.wants packet (swarm s2) of
      Just (fid, Nothing) | Just inf <- Swarm.fileInfo fid (swarm s2) ->
        let (s3, served) = start now p sha1Info fid (Info.encode inf) s2 in (s3, outs <> served <> shared)
      Just (fid, Just n) | room p s2 -> (s2, outs <> [ChunkWanted p fid n] <> shared)
      _ -> (s2, outs <> shared)

-- | Forward a history request to the caller. Because answering a request can
-- be expensive, we rate-limit each peer to one every 'logGap' seconds and only
-- remember the latest pending range.
wantLog :: Ord p => Seconds -> p -> Range -> Share p -> Step p
wantLog now p r s = case Map.lookup p (wantedLogs s) of
  Just (at, _) | now - at < logGap -> (s { wantedLogs = Map.insert p (at, Just r) (wantedLogs s) }, [])
  _                                -> (s { wantedLogs = Map.insert p (now, Nothing) (wantedLogs s) }, [HistoryWanted p r])

logGap :: Seconds
logGap = 2

-- | Maximum concurrent chunk transfers per peer. Clients normally request 5 at
-- a time, so anything above this is probably a stale request we can just drop.
maxSending :: Int
maxSending = 8

room :: Ord p => p -> Share p -> Bool
room p s = Transfer.sending p (transfers s) < maxSending

-- | Send a chunk requested via 'ChunkWanted' to the peer.
sendChunk :: Ord p => Seconds -> p -> FileId -> Int -> BS.ByteString -> Share p -> Step p
sendChunk now p fid n bytes s = case Swarm.fileInfo fid (swarm s) of
  Just inf
    | room p s, Just h <- Info.chunkHash inf n, BS.length bytes == Info.chunkLength inf n
    , Just (i, step) <- offer now p sha1Chunk h bytes s -> fromTransfer now step s { outgoing = Map.insert (p, i) fid (outgoing s) }
  _ -> (s, [])

offer :: Ord p => Seconds -> p -> FileKind -> BS.ByteString -> BS.ByteString -> Share p -> Maybe (TransferId, (Transfers p, [Transfer.Output p]))
offer now p kind name bytes = Transfer.start now p kind name (fromIntegral (BS.length bytes)) (\off len -> BS.take len (BS.drop (fromIntegral off) bytes)) . transfers

start :: Ord p => Seconds -> p -> FileKind -> BS.ByteString -> BS.ByteString -> Share p -> Step p
start now p kind name bytes s = maybe (s, []) (\(_, step) -> fromTransfer now step s) (offer now p kind name bytes s)

-- | Forward transfer events (offers, data chunks, and completions) to the
-- swarm.
fromTransfer :: Ord p => Seconds -> (Transfers p, [Transfer.Output p]) -> Share p -> Step p
fromTransfer now (t, outs) s0 = foldl one (s0 { transfers = t }, []) outs
  where
    one (s, acc) = \case
      Transfer.Send p packet -> (counted p packet s, acc <> [Send p packet])
      Transfer.Offered p i kind ident size
        | kind == historyRange, Just r <- History.decodeRange ident, r `elem` Map.findWithDefault [] p (askedLogs s), size <= maxLog ->
            let s' = s { askedLogs = Map.adjust (filter (/= r)) p (askedLogs s), logs = Map.insert (p, i) [] (logs s) }
                (s'', o) = fromTransfer now (Transfer.accept now p i (transfers s')) s'
            in (s'', acc <> o)
      Transfer.Offered p i kind fid size ->
        let (yes, sw) = Swarm.offered p i kind fid size (swarm s)
            s' = s { swarm = sw }
        in if yes then let (s'', o) = fromTransfer now (Transfer.accept now p i (transfers s')) s' in (s'', acc <> o) else (s' { transfers = Transfer.decline p i (transfers s') }, acc)
      Transfer.Got p i _ bytes
        | Map.member (p, i) (logs s) -> (s { logs = Map.adjust (bytes :) (p, i) (logs s) }, acc)
        | otherwise ->
            let counting = maybe id (\fid -> Stats.received now fid (BS.length bytes)) (Swarm.receiving p i (swarm s))
            in (s { swarm = Swarm.got p i bytes (swarm s), tally = counting (tally s) }, acc)
      Transfer.Received p i ok
        | Just parts <- Map.lookup (p, i) (logs s) ->
            ( s { logs = Map.delete (p, i) (logs s) }
            , acc <> [History p entries | ok, Just entries <- [History.decodeLog (BS.concat (reverse parts))]] )
        | otherwise -> let (sw, o) = Swarm.received p i ok (swarm s) in (s { swarm = sw }, acc <> map fromSwarm o)
      Transfer.Sent p i _ -> (s { outgoing = Map.delete (p, i) (outgoing s) }, acc)
    counted p packet s = case packet of
      Data i _ bytes | Just fid <- Map.lookup (p, i) (outgoing s) -> s { tally = Stats.sent now fid (BS.length bytes) (tally s) }
      _ -> s

fromSwarm :: Swarm.Output p -> Output p
fromSwarm = \case
  Swarm.Send p packet -> Send p packet
  Swarm.SendAll packet -> SendAll packet
  Swarm.Learned fid inf -> Learned fid inf
  Swarm.Chunk fid n bytes -> Chunk fid n bytes
  Swarm.Finished fid -> Finished fid

-- | Advance timers and pending transfers. Call this frequently while transfers
-- are active (NGCFT1 clients call it every 5 ms).
tick :: Ord p => Seconds -> Share p -> Step p
tick now s0 = (s2, outs1 <> map fromSwarm outs2 <> outs3)
  where
    (s1, outs1) = fromTransfer now (Transfer.tick now (transfers s0)) s0 { tally = Stats.tick now (tally s0) }
    (sw, outs2) = Swarm.tick now (swarm s1)
    (s2, outs3) = foldl (\(s, outs) (p, r) -> (outs <>) <$> wantLog now p r s) (s1 { swarm = sw }, [])
      [(p, r) | (p, (at, Just r)) <- Map.toList (wantedLogs s1), now - at >= logGap]

download :: Ord p => p -> FileId -> Share p -> Share p
download p fid s = s { swarm = Swarm.download p fid (swarm s) }

-- | Fetch just the metadata for a file announced by a peer. This will emit
-- 'Learned' once it arrives.
learn :: Ord p => p -> FileId -> Share p -> Share p
learn p fid s = s { swarm = Swarm.learn p fid (swarm s) }

-- | Download all chunks of a file using an 'Info' value (e.g. from 'Learned'
-- or saved before a restart).
fetch :: Info -> Share p -> Share p
fetch inf s = s { swarm = Swarm.fetch inf (swarm s) }

pause :: FileId -> Share p -> Share p
pause fid s = s { swarm = Swarm.pause fid (swarm s) }

-- | Pause a file after failing to persist a chunk (e.g. on a full disk).
-- Calling 'fetch' will request the missing chunk again.
lost :: FileId -> Int -> Share p -> Share p
lost fid n s = s { swarm = Swarm.lost fid n (swarm s) }

prioritise :: Priority -> FileId -> Share p -> Share p
prioritise prio fid s = s { swarm = Swarm.prioritise prio fid (swarm s) }

-- | Set the byte offset the client is currently reading from (e.g. during
-- playback). Chunks from this offset onwards are prioritised.
readFrom :: Word64 -> FileId -> Share p -> Share p
readFrom offset fid s = s { swarm = Swarm.readFrom offset fid (swarm s) }

stats :: Seconds -> FileId -> Share p -> Stats
stats now fid = Stats.stats now fid . tally

-- | Whether any transfers are active. Call 'tick' every few milliseconds while
-- busy; otherwise once a second should be enough.
busy :: Share p -> Bool
busy = Transfer.active . transfers

-- | Announce and share a file in the group under this message ID. Requested
-- chunks will be emitted via 'ChunkWanted'.
share :: Word32 -> Info -> Share p -> Step p
share m inf s = (s { swarm = Swarm.share fid inf (swarm s) }, [SendAll (Message m sha1Info fid)])
  where fid = Info.hash inf

-- | Serve a complete file without announcing it (e.g. after a restart).
seed :: Info -> Share p -> Share p
seed inf s = s { swarm = Swarm.share (Info.hash inf) inf (swarm s) }

-- | Seed a complete file requested via 'FileWanted'. This just notifies the
-- peer so it can request the info and chunks.
found :: p -> Info -> Share p -> Step p
found p inf s = (seed inf s, [Send p (HaveAll sha1Info (Info.hash inf))])

-- | Request group messages in this time range from a peer. Other clients
-- typically request 'History.lastTwoDays' when a peer joins.
requestHistory :: Ord p => p -> Range -> Share p -> Step p
requestHistory p r s = (s { askedLogs = Map.insertWith (<>) p [r] (askedLogs s) }, [Send p (Request historyRange (History.encodeRange r))])

-- | Send the messages requested via 'HistoryWanted' to the peer.
answerHistory :: Ord p => Seconds -> p -> Range -> [Entry] -> Share p -> Step p
answerHistory now p r entries = start now p historyRange (History.encodeRange r) (History.encodeLog entries)

-- | Maximum accepted chatlog size. Larger logs are rejected because decoding
-- them can use around 20x as much memory.
maxLog :: Word64
maxLog = 4 * 1024 * 1024

-- | Notify the swarm that a peer joined the group.
joined :: Seconds -> Share p -> Step p
joined now s = (s { swarm = Swarm.joined now (swarm s) }, [])

-- | Remove all state for a peer that left the group.
leave :: Ord p => p -> Share p -> Step p
leave p s = (s { transfers = t, swarm = Swarm.leave p (swarm s), askedLogs = Map.delete p (askedLogs s), logs = Map.filterWithKey (\(q, _) _ -> q /= p) (logs s), wantedLogs = Map.delete p (wantedLogs s), outgoing = Map.filterWithKey (\(q, _) _ -> q /= p) (outgoing s) }, [])
  where (t, _) = Transfer.leave p (transfers s)
