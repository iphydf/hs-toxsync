{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
{-# LANGUAGE TupleSections #-}
-- | Multi-peer SHA1 file sharing swarm for Tox groups. It fetches file metadata
-- first, requests chunks from advertising peers, and verifies every chunk
-- against SHA1. Callers feed in outputs from "Tox.Share.Transfer" and send out
-- the resulting packets.
module Tox.Share.Swarm
  ( Swarm
  , FileId
  , Output (..)
  , Priority (..)
  , empty
  , download
  , learn
  , fetch
  , pause
  , lost
  , prioritise
  , readFrom
  , share
  , wants
  , unknown
  , fileInfo
  , heard
  , offered
  , got
  , received
  , receiving
  , tick
  , joined
  , leave
  ) where

import           Control.Applicative ((<|>))
import           Data.Bits           (setBit, shiftR, testBit)
import qualified Data.ByteString     as BS
import qualified Data.Map.Strict     as Map
import           Data.Maybe          (isNothing, listToMaybe)
import qualified Data.Set            as Set
import           Data.Word           (Word64)
import           System.Random       (StdGen, uniform, uniformR)

import qualified Tox.Share.Info      as Info
import           Tox.Share.Info      (Info)
import           Tox.Share.Packet    (FileKind (..), Packet (..), TransferId,
                                      sha1Chunk, sha1Info)

type Seconds = Double

-- | SHA1 hash of the encoded file 'Info'.
type FileId = BS.ByteString

data Swarm p = Swarm
  { files    :: Map.Map FileId (File p)
  , incoming :: Map.Map (p, TransferId) Incoming
  , gen      :: StdGen
  , turn     :: Maybe FileId
    -- ^ Next file in round-robin order for chunk selection on the next tick.
  }

data File p = File
  { info      :: Maybe Info
  , infoAsked :: Maybe Seconds
  , have      :: Set.Set Int
  , asked     :: Map.Map Int (p, Seconds)
  , holders   :: Map.Map p Holding
    -- ^ Participating peers mapped to advertised chunks. A peer may have an
    -- empty set at first.
  , announce  :: Maybe (Seconds, Seconds)
    -- ^ Next announcement timestamp and backoff interval while downloading.
  , wanted    :: Bool
    -- ^ True if we want the file chunks rather than just the metadata.
  , priority  :: Priority
  , waited    :: Int
    -- ^ Number of ticks elapsed since this file last requested chunks.
  , readHead  :: Word64
    -- ^ Byte offset the client is currently reading. We prioritise chunks from
    -- this point onwards.
  , index     :: Map.Map BS.ByteString [Int]
    -- ^ Chunk hash index built once we download or share the file. We skip this
    -- for learned-only files because metadata can be huge.
  }

blank :: File p
blank = File
  { info = Nothing, infoAsked = Nothing, have = Set.empty, asked = Map.empty, holders = Map.empty
  , announce = Nothing, wanted = False, priority = Normal, waited = 0, readHead = 0, index = Map.empty }

-- | Populate the chunk hash index once we start downloading or sharing.
indexed :: File p -> File p
indexed f = case info f of
  Just inf | Map.null (index f), wanted f || not (Set.null (have f)) ->
    f { index = Map.fromListWith (<>) [(h, [n]) | (n, h) <- zip [0 ..] (Info.chunks inf)] }
  _ -> f

data Priority = Highest | High | Normal | Low | Lowest
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Number of ticks a file must wait between chunk requests.
waits :: Priority -> Int
waits = \case
  Highest -> 0
  High    -> 1
  Normal  -> 2
  Low     -> 4
  Lowest  -> 8

data Holding = Everything | Some (Set.Set Int)

-- | Buffered data for an accepted incoming transfer.
data Incoming
  = IncomingInfo FileId [BS.ByteString]
  | IncomingChunk FileId [Int] [BS.ByteString]

data Output p
  = Send p Packet
  | SendAll Packet
  | Learned FileId Info
    -- ^ File metadata received before downloading chunks.
  | Chunk FileId Int BS.ByteString
    -- ^ A SHA1-verified chunk to write at @index * chunkSize@.
  | Finished FileId
  deriving (Eq, Show)

-- | Interval before retrying an unanswered metadata request.
infoRetry :: Seconds
infoRetry = 15

-- | Timeout before a pending chunk request can be reassigned.
chunkRetry :: Seconds
chunkRetry = 60

-- | Maximum concurrent chunk requests and incoming transfers per peer.
maxRequests :: Int
maxRequests = 5

-- | Maximum number of files we request metadata for concurrently.
maxInfoRequests :: Int
maxInfoRequests = 6

-- | Initial interval between PC1 download announcements (doubled on each retry
-- after the immediate first announcement).
firstGap :: Seconds
firstGap = 60

-- | Maximum number of chunks represented in a single BITSET packet.
bitsetChunks :: Int
bitsetChunks = 8 * 512

-- | Maximum accepted metadata size; larger info blobs are rejected.
maxInfo :: Word64
maxInfo = 100 * 1024 * 1024

-- | Create an empty swarm. The RNG is used to pick random starting points for
-- chunk requests so peers downloading together can exchange pieces.
empty :: StdGen -> Swarm p
empty g = Swarm Map.empty Map.empty g Nothing

download :: Ord p => p -> FileId -> Swarm p -> Swarm p
download p fid = want fid . learn p fid

-- | Request just the file metadata so the client can show name and size.
learn :: Ord p => p -> FileId -> Swarm p -> Swarm p
learn p fid s = s { files = Map.insertWith (\_ f -> f { holders = Map.insert p Everything (holders f) }) fid fresh (files s) }
  where fresh = blank { holders = Map.singleton p Everything }

-- | Start downloading chunks for a file with known metadata. We ask known
-- holders and any peers that answer our announcements.
fetch :: Info -> Swarm p -> Swarm p
fetch inf s = want fid s { files = Map.insertWith (\_ f -> f { info = info f <|> Just inf }) fid fresh (files s) }
  where
    fid = Info.hash inf
    fresh = blank { info = Just inf }

want :: FileId -> Swarm p -> Swarm p
want fid s = s { files = Map.adjust (\f -> indexed f { wanted = True, announce = announce f <|> Just (0, firstGap) }) fid (files s) }

-- | Stop requesting chunks and announcements until 'fetch' is called again.
pause :: FileId -> Swarm p -> Swarm p
pause fid s = s { files = Map.adjust (\f -> f { wanted = False, announce = Nothing }) fid (files s) }

-- | Mark a chunk as missing after a write failure and pause the file until
-- 'fetch' is called again.
lost :: FileId -> Int -> Swarm p -> Swarm p
lost fid n s = pause fid s { files = Map.adjust (\f -> f { have = Set.delete n (have f) }) fid (files s) }

prioritise :: Priority -> FileId -> Swarm p -> Swarm p
prioritise prio fid s = s { files = Map.adjust (\f -> f { priority = prio }) fid (files s) }

-- | Set the byte offset the client is reading from. Roughly half of the chunk
-- picks will favour chunks starting at this offset.
readFrom :: Word64 -> FileId -> Swarm p -> Swarm p
readFrom offset fid s = s { files = Map.adjust (\f -> f { readHead = offset }) fid (files s) }

-- | Register a complete local file for seeding.
share :: FileId -> Info -> Swarm p -> Swarm p
share fid inf s = s { files = Map.insertWith keep fid whole (files s) }
  where
    whole = indexed blank { info = Just inf, have = Set.fromList [0 .. Info.chunkCount inf - 1] }
    keep _ f = f { info = Just inf, have = have whole, announce = Nothing, index = index whole }

-- | Inspect a REQUEST packet and return either @Just (fid, Nothing)@ for file
-- metadata or @Just (fid, Just idx)@ for an available chunk index to send via
-- "Tox.Share.Transfer".
wants :: Packet -> Swarm p -> Maybe (FileId, Maybe Int)
wants packet s = case packet of
  Request kind fid
    | kind == sha1Info, Just f <- Map.lookup fid (files s), Just _ <- info f -> Just (fid, Nothing)
    | kind == sha1Chunk -> listToMaybe
        [ (file, Just n)
        | (file, f) <- Map.toList (files s), n <- Map.findWithDefault [] fid (index f), Set.member n (have f) ]
  _ -> Nothing

-- | Return the file ID if a peer requests or announces a file we have no
-- metadata for.
unknown :: Packet -> Swarm p -> Maybe FileId
unknown packet s = case packet of
  Request kind fid | kind == sha1Info -> missing fid
  Announce ident                      -> missing =<< announced ident
  _                                   -> Nothing
  where missing fid = if isNothing (fileInfo fid s) then Just fid else Nothing

fileInfo :: FileId -> Swarm p -> Maybe Info
fileInfo fid = (>>= info) . Map.lookup fid . files

-- | Process HAVE, BITSET, HAVE_ALL, REQUEST, and PC1 Announce packets from a
-- peer. Announcements are answered with our available chunks. Any peer that
-- announces a file or requests its chunks is added as a participant so it
-- receives HAVE updates as we download new chunks.
heard :: Ord p => p -> Packet -> Swarm p -> (Swarm p, [Output p])
heard p packet s = case packet of
  Have kind fid chunks | kind == sha1Info -> (holding p (map fromIntegral chunks) fid s, [])
  Bitset kind fid first bits | kind == sha1Info -> (holding p [fromIntegral first + i | i <- [0 .. 8 * BS.length bits - 1], bit bits i] fid s, [])
  -- If a peer advertises HAVE_ALL, it can serve the metadata immediately, so
  -- shorten the retry timer instead of waiting the full 'infoRetry'.
  HaveAll kind fid | kind == sha1Info ->
    (s { files = Map.adjust (\f -> f { holders = Map.insert p Everything (holders f), infoAsked = subtract (infoRetry - 2) <$> infoAsked f }) fid (files s) }, [])
  Request kind h | kind == sha1Chunk -> (takingPart p h s, [])
  Announce ident | Just fid <- announced ident, Just f <- Map.lookup fid (files s) ->
    (holding p [] fid s, [Send p h | Just inf <- [info f], not (Set.null (have f)), h <- haves fid inf (have f)])
  _ -> (s, [])
  where
    -- Bit 7 is the first chunk (MSB-first order).
    bit bits i = testBit (BS.index bits (i `div` 8)) (7 - i `mod` 8)

-- | Record the chunk indices advertised by a peer (which may be empty).
-- Out-of-range indices are ignored; if we do not have the metadata yet, we
-- cannot validate chunk indices.
holding :: Ord p => p -> [Int] -> FileId -> Swarm p -> Swarm p
holding p ns fid s = s { files = Map.adjust (\f -> f { holders = Map.alter (Just . more (maybe 0 Info.chunkCount (info f))) p (holders f) }) fid (files s) }
  where
    more n = \case
      Just Everything -> Everything
      old | theirs <- foldr Set.insert (known old) (filter (< n) ns) ->
        if n > 0 && Set.size theirs == n then Everything else Some theirs
    known = \case
      Just (Some theirs) -> theirs
      _                  -> Set.empty

-- | Register a peer as participating in any file matching the chunk hash.
takingPart :: Ord p => p -> BS.ByteString -> Swarm p -> Swarm p
takingPart p h s = foldr (holding p []) s [fid | (fid, f) <- Map.toList (files s), Map.member h (index f)]

-- | Decide whether to accept a transfer offered by "Tox.Share.Transfer". We
-- accept either missing metadata for a tracked file or a needed chunk that is
-- not already being downloaded.
offered :: Ord p => p -> TransferId -> FileKind -> BS.ByteString -> Word64 -> Swarm p -> (Bool, Swarm p)
offered p i kind fid size s0
  | kind == sha1Info, Just f <- Map.lookup fid (files s), isNothing (info f), size <= maxInfo, not (any isInfo (Map.elems (incoming s))) =
      (True, s { incoming = Map.insert (p, i) (IncomingInfo fid []) (incoming s) })
  | kind == sha1Chunk, (file, f, n : ns) : _ <- missing, fromIntegral size == maybe 0 (`Info.chunkLength` n) (info f) =
      (True, s { incoming = Map.insert (p, i) (IncomingChunk file (n : ns) []) (incoming s)
               , files = Map.insert file f { asked = foldr Map.delete (asked f) (n : ns) } (files s) })
  | otherwise = (False, s)
  where
    s | kind == sha1Chunk = takingPart p fid s0
      | otherwise = s0
    isInfo (IncomingInfo other _) = other == fid
    isInfo _                      = False
    coming = Set.fromList [(file, n) | IncomingChunk file ns _ <- Map.elems (incoming s), n <- ns]
    missing =
      [ (file, f, ns)
      | (file, f) <- Map.toList (files s), wanted f
      , let ns = [n | n <- Map.findWithDefault [] fid (index f), Set.notMember n (have f), Set.notMember (file, n) coming]
      , not (null ns) ]

-- | Append incoming bytes for an accepted transfer.
got :: Ord p => p -> TransferId -> BS.ByteString -> Swarm p -> Swarm p
got p i bytes s = s { incoming = Map.adjust add (p, i) (incoming s) }
  where
    add (IncomingInfo fid parts)     = IncomingInfo fid (bytes : parts)
    add (IncomingChunk fid ns parts) = IncomingChunk fid ns (bytes : parts)

-- | Finalise an accepted transfer. It only emits the assembled payload if the
-- transfer succeeded and its SHA1 hash matches.
received :: Ord p => p -> TransferId -> Bool -> Swarm p -> (Swarm p, [Output p])
received p i ok s0 = case Map.lookup (p, i) (incoming s0) of
  Just (IncomingInfo fid parts)
    | ok, bytes <- BS.concat (reverse parts), Info.sha1 bytes == fid, Just inf <- Info.decode bytes ->
        (s { files = Map.adjust (\f -> indexed f { info = Just inf }) fid (files s) }, [Learned fid inf])
  Just (IncomingChunk fid ns@(n0 : _) parts)
    | ok, Just f <- Map.lookup fid (files s), Just inf <- info f, bytes <- BS.concat (reverse parts)
    , Just (Info.sha1 bytes) == Info.chunkHash inf n0 ->
        let done = Set.size (foldr Set.insert (have f) ns) == Info.chunkCount inf
            f' = f { have = foldr Set.insert (have f) ns, announce = if done then Nothing else announce f }
            tell = [Send q (Have sha1Info fid (map fromIntegral ns)) | q <- Map.keys (holders f), q /= p]
        in (s { files = Map.insert fid f' (files s) }, [Chunk fid n bytes | n <- ns] <> tell <> [Finished fid | done])
  _ -> (s, [])
  where s = s0 { incoming = Map.delete (p, i) (incoming s0) }

-- | Return the file ID for an active incoming chunk transfer, if any.
receiving :: Ord p => p -> TransferId -> Swarm p -> Maybe FileId
receiving p i s = case Map.lookup (p, i) (incoming s) of
  Just (IncomingChunk fid _ _) -> Just fid
  _                            -> Nothing

-- | Issue pending metadata requests, chunk requests, and PC1 announcements.
-- We ask each peer for at most 'maxRequests' chunks (and at most a third of
-- the file) starting from random offsets. This rotates files in turn and skips
-- ticks based on 'Priority'.
tick :: Ord p => Seconds -> Swarm p -> (Swarm p, [Output p])
tick now s0 = foldr announceFile (s2 { turn = listToMaybe (drop 1 order) }, asks) order
  where
    s1 = s0 { files = Map.map (\f -> f { asked = Map.filter ((> now - chunkRetry) . snd) (asked f) }) (files s0) }
    order = let (before, after) = span ((< turn s0) . Just) (Map.keys (files s1)) in after <> before
    (s2, asks, _, _) = foldl askFile (s1, [], open, infos) order
    open = Map.fromListWith (+) ([(p, 1 :: Int) | f <- Map.elems (files s1), (p, _) <- Map.elems (asked f)] <> [(p, 1) | ((p, _), IncomingChunk {}) <- Map.toList (incoming s1)])
    infos = length [() | IncomingInfo {} <- Map.elems (incoming s1)] + length [() | f <- Map.elems (files s1), isNothing (info f), Just t <- [infoAsked f], t > now - infoRetry]
    announceFile fid (s, outs) = case Map.lookup fid (files s) of
      Just f | Just (at, gap) <- announce f, at <= now ->
        (s { files = Map.insert fid f { announce = Just (now + gap, 2 * gap) } (files s) }, SendAll (Announce (announcing fid)) : outs)
      _ -> (s, outs)
    askFile acc@(s, outs, counts, asking) fid = case Map.lookup fid (files s) of
      Nothing -> acc
      Just f -> case info f of
        Nothing
          | asking < maxInfoRequests, maybe True (<= now - infoRetry) (infoAsked f), not (Map.null (holders f)) ->
              let (k, g) = uniformR (0, Map.size (holders f) - 1) (gen s)
                  p = fst (Map.elemAt k (holders f))
              in (s { files = Map.insert fid f { infoAsked = Just now } (files s), gen = g }, outs <> [Send p (Request sha1Info fid)], counts, asking + 1)
          | otherwise -> acc
        Just inf
          | not (wanted f) -> acc
          | waited f < waits (priority f) -> (s { files = Map.insert fid f { waited = waited f + 1 } (files s) }, outs, counts, asking)
          | otherwise ->
              let coming = Set.fromList [n | IncomingChunk other ns _ <- Map.elems (incoming s), other == fid, n <- ns]
                  needed n = Set.notMember n (have f) && Map.notMember n (asked f) && Set.notMember n coming
                  (picked, counts', g) = foldl (pick f inf needed) ([], counts, gen s) (Map.toList (holders f))
                  f' = f { asked = foldr (\(p, n) -> Map.insert n (p, now)) (asked f) picked, waited = 0 }
              in (s { files = Map.insert fid f' (files s), gen = g }, outs <> [Send p (Request sha1Chunk h) | (p, n) <- picked, Just h <- [Info.chunkHash inf n]], counts', asking)
    pick f inf needed (picked, counts, g) (p, held) =
      let count = Info.chunkCount inf
          room = min (maxRequests - Map.findWithDefault 0 p counts) (max 1 (count `div` 3))
          (from, g1) = uniformR (0, count - 1) g
          headAt = fromIntegral (readHead f `div` fromIntegral (Info.chunkSize inf))
          taken = Set.fromList (map snd picked)
          has n = case held of
            Everything  -> True
            Some theirs -> Set.member n theirs
          wanting n = has n && needed n && Set.notMember n taken
          (ns, g') = mixed room g1 (filter wanting ([from .. count - 1] <> [0 .. from - 1])) (filter wanting [if headAt < count then headAt else 0 .. count - 1])
      in (picked <> map (p,) ns, Map.insertWith (+) p (length ns) counts, g')

-- | Pick up to @n@ distinct elements by flipping a coin between the two lists
-- at each step. If one list runs out, just take from the other.
mixed :: Int -> StdGen -> [Int] -> [Int] -> ([Int], StdGen)
mixed n g xs ys
  | n <= 0 = ([], g)
  | otherwise = case (if heads then xs else ys) <> xs <> ys of
      []    -> ([], g')
      x : _ | (rest, g'') <- mixed (n - 1) g' (filter (/= x) xs) (filter (/= x) ys) -> (x : rest, g'')
  where (heads, g') = uniform g

-- | Encode a PC1 file announcement payload (4-byte file kind followed by the
-- file ID).
announcing :: FileId -> BS.ByteString
announcing = (BS.pack [fromIntegral (k `shiftR` n) | n <- [0, 8, 16, 24]] <>)
  where FileKind k = sha1Info

announced :: BS.ByteString -> Maybe FileId
announced ident = if announcing fid == ident then Just fid else Nothing
  where fid = BS.drop 4 ident

-- | Build availability packets for a file. This emits a single HAVE_ALL if
-- complete, or BITSET packets otherwise.
haves :: FileId -> Info -> Set.Set Int -> [Packet]
haves fid inf ours
  | Set.size ours == count = [HaveAll sha1Info fid]
  | otherwise = [Bitset sha1Info fid (fromIntegral first) (bits first) | first <- [0, bitsetChunks .. count - 1]]
  where
    count = Info.chunkCount inf
    bits first = BS.pack
      [ foldr (\j b -> if Set.member (first + 8 * byte + j) ours then setBit b (7 - j) else b) 0 [0 .. 7]
      | byte <- [0 .. (min bitsetChunks (count - first) + 7) `div` 8 - 1] ]


-- | Shorten announcement timers when a new peer joins the group, because they
-- might actually have files we are downloading.
joined :: Seconds -> Swarm p -> Swarm p
joined now s = s { files = Map.map (\f -> f { announce = sooner <$> announce f }) (files s) }
  where sooner (at, gap) = (now + 0.1 * max 0 (at - now), 0.9 * gap)

-- | Remove all state for a peer that left the group.
leave :: Ord p => p -> Swarm p -> Swarm p
leave p s = s
  { files = Map.map (\f -> f { holders = Map.delete p (holders f), asked = Map.filter ((/= p) . fst) (asked f) }) (files s)
  , incoming = Map.filterWithKey (\(q, _) _ -> q /= p) (incoming s)
  }
