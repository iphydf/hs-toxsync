{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
-- | Runs the conformance cases in @test/share/conformance@ shared across all
-- Tox.Share implementations. If @BLESS=1@ is set, this writes our actual
-- outputs back into the JSON files instead of asserting.
module Tox.Share.ConformanceSpec (spec) where

import           Control.Monad          (foldM, forM_, unless)
import           Data.Aeson             (FromJSON, Value (..), object, (.=))
import qualified Data.Aeson             as Aeson
import qualified Data.Aeson.Key         as Key
import qualified Data.Aeson.KeyMap      as KeyMap
import           Data.Aeson.Types       (Parser, parseEither, withObject, (.:),
                                         (.:?))
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy   as BL
import           Data.Foldable          (toList)
import           Data.Maybe             (isJust)
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import qualified Data.Vector            as Vector
import           Data.Word              (Word16)
import           System.Directory       (doesFileExist)
import           System.Environment     (lookupEnv)
import           System.Random          (mkStdGen)
import           Test.Hspec

import           Tox.Share.History
import qualified Tox.Share.Info         as Info
import           Tox.Share.Packet
import qualified Tox.Share.Swarm        as Swarm
import           Tox.Share.Swarm        (Swarm)
import           Tox.Share.Transfer

-- | Fill in expected outputs and return any mismatches for each case.
type Run = Value -> Either String (Value, [(Text, [String])])

spec :: Spec
spec = do
  caseFile "codec" (lists [("packets", packetCase), ("infos", infoCase), ("chunk_sizes", chunkSizeCase), ("ranges", rangeCase), ("logs", logCase)])
  caseFile "transfers" (items "cases" transferCase)
  caseFile "swarm" (items "cases" swarmCase)

caseFile :: String -> Run -> Spec
caseFile name run = describe name $ do
  found <- runIO (readCases [ "hs-toxsync/test/share/conformance", "test/share/conformance" ])
  bless <- runIO (isJust <$> lookupEnv "BLESS")
  case found >>= \(path, json) -> (path,) <$> run json of
    Left e -> it "reads" (expectationFailure e)
    Right (path, (blessed, byCase))
      | bless -> it "blesses" (blessInto path blessed)
      | otherwise -> forM_ byCase $ \(caseName, problems) ->
          it (Text.unpack caseName) $ unless (null problems) (expectationFailure (unlines problems))
  where
    readCases (dir : rest) = doesFileExist (fileIn dir) >>= \case
      True  -> fmap (fileIn dir,) <$> Aeson.eitherDecodeFileStrict (fileIn dir)
      False -> readCases rest
    readCases [] = pure (Left ("No " <> name <> ".json"))
    fileIn dir = dir <> "/" <> name <> ".json"
    -- Under @bazel run@, write the file in the workspace, not in the runfiles.
    blessInto path blessed = do
      workspace <- lookupEnv "BUILD_WORKSPACE_DIRECTORY"
      let target = maybe path (\w -> w <> "/hs-toxsync/test/share/conformance/" <> name <> ".json") workspace
      BL.writeFile target (Aeson.encode blessed)

-- | Run the items of each list in the file.
lists :: [(Key.Key, Aeson.Object -> Either String (Text, Aeson.Object, [String]))] -> Run
lists = foldr (\(key, runItem) rest json -> do
  (json', byCase) <- items key runItem json
  fmap (byCase <>) <$> rest json') (\json -> Right (json, []))

-- | Run each item of a list in the file.
items :: Key.Key -> (Aeson.Object -> Either String (Text, Aeson.Object, [String])) -> Run
items key runItem = \case
  Object top | Just (Array xs) <- KeyMap.lookup key top -> do
    done <- mapM one (toList xs)
    pure (Object (KeyMap.insert key (Array (Vector.fromList [Object o | (_, o, _) <- done])) top), [(n, ps) | (n, _, ps) <- done])
  _ -> Left ("No list " <> Key.toString key)
  where
    one (Object o) = runItem o
    one _          = Left "A case isn't an object"

field :: FromJSON a => Aeson.Object -> Key.Key -> Either String a
field o k = parseEither (.: k) o

-- | Merge computed outputs into a test case and report any differing fields.
results :: Aeson.Object -> [(Key.Key, Value)] -> (Aeson.Object, [String])
results o rs =
  ( foldr (uncurry KeyMap.insert) o rs
  , [Key.toString k <> ": expected " <> maybe "nothing" shown (KeyMap.lookup k o) <> ", got " <> shown v | (k, v) <- rs, KeyMap.lookup k o /= Just v]
  )

shown :: Value -> String
shown = Text.unpack . Text.decodeUtf8 . BL.toStrict . Aeson.encode

-- Codec

packetCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
packetCase o = do
  name <- field o "name"
  channel <- field o "channel" >>= \case
    "public"  -> Right Public
    "private" -> Right Private
    other     -> Left ("Unknown channel " <> Text.unpack other)
  bytes <- field o "bytes" >>= unhex
  let decoded = decode channel bytes
      (o', problems) = results o
        [ ("packet", maybe Null packetJson decoded)
        , ("round_trip", Bool (fmap encode decoded == Just bytes))
        ]
  pure (name, o', problems)

hex :: BS.ByteString -> Text
hex = Text.decodeUtf8 . Base16.encode

unhex :: Text -> Either String BS.ByteString
unhex = Base16.decode . Text.encodeUtf8

packetJson :: Packet -> Value
packetJson = \case
  Request k i           -> tagged "request" ["kind" .= kind k, "id" .= hex i]
  Init k size t i       -> tagged "init" ["kind" .= kind k, "size" .= size, "transfer" .= t, "id" .= hex i]
  Init2 k size t f i    -> tagged "init2" ["kind" .= kind k, "size" .= size, "transfer" .= t, "flags" .= f, "id" .= hex i]
  InitAck t size f      -> tagged "init_ack" ["transfer" .= t, "max_data" .= size, "flags" .= f]
  Data t sequ bytes     -> tagged "data" ["transfer" .= t, "seq" .= sequ, "data" .= hex bytes]
  DataAck t sequs       -> tagged "data_ack" ["transfer" .= t, "seqs" .= sequs]
  Message m k i         -> tagged "message" ["message_id" .= m, "kind" .= kind k, "id" .= hex i]
  Have k i chunks       -> tagged "have" ["kind" .= kind k, "id" .= hex i, "chunks" .= chunks]
  Bitset k i first bits -> tagged "bitset" ["kind" .= kind k, "id" .= hex i, "first" .= first, "bits" .= hex bits]
  HaveAll k i           -> tagged "have_all" ["kind" .= kind k, "id" .= hex i]
  Announce i            -> tagged "announce" ["id" .= hex i]
  where
    kind (FileKind k) = k

tagged :: Key.Key -> [(Key.Key, Value)] -> Value
tagged tag fields = object [tag .= object fields]

packetFrom :: Value -> Parser Packet
packetFrom = withObject "packet" $ \o -> case KeyMap.toList o of
  [(tag, Object f)] -> case Key.toText tag of
    "request"  -> Request <$> kind f <*> bytes f "id"
    "init"     -> Init <$> kind f <*> f .: "size" <*> f .: "transfer" <*> bytes f "id"
    "init2"    -> Init2 <$> kind f <*> f .: "size" <*> f .: "transfer" <*> f .: "flags" <*> bytes f "id"
    "init_ack" -> InitAck <$> f .: "transfer" <*> f .: "max_data" <*> f .: "flags"
    "data"     -> Data <$> f .: "transfer" <*> f .: "seq" <*> bytes f "data"
    "data_ack" -> DataAck <$> f .: "transfer" <*> f .: "seqs"
    "message"  -> Message <$> f .: "message_id" <*> kind f <*> bytes f "id"
    "have"     -> Have <$> kind f <*> bytes f "id" <*> f .: "chunks"
    "bitset"   -> Bitset <$> kind f <*> bytes f "id" <*> f .: "first" <*> bytes f "bits"
    "have_all" -> HaveAll <$> kind f <*> bytes f "id"
    "announce" -> Announce <$> bytes f "id"
    other      -> fail ("Unknown packet " <> Text.unpack other)
  _ -> fail "A packet is one tag with its fields"
  where
    kind f = FileKind <$> f .: "kind"
    bytes f k = f .: k >>= either fail pure . unhex

-- | The fields of an info.
infoJson :: Info.Info -> Value
infoJson i = object
  [ "name" .= hex (Info.name i), "size" .= Info.size i, "chunk_size" .= Info.chunkSize i
  , "chunks" .= map hex (Info.chunks i) ]

infoCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
infoCase o = do
  n <- field o "name"
  bytes <- field o "bytes" >>= unhex
  let decoded = Info.decode bytes
      (o', problems) = results o
        [ ("info", maybe Null infoJson decoded)
        , ("id", maybe Null (String . hex . Info.hash) decoded)
        , ("round_trip", Bool (fmap Info.encode decoded == Just bytes))
        ]
  pure (n, o', problems)

chunkSizeCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
chunkSizeCase o = do
  fileSize <- field o "size"
  let (o', problems) = results o [("chunk_size", Aeson.toJSON (Info.chunkSizeFor fileSize))]
  pure (Text.pack (show fileSize <> " bytes"), o', problems)

rangeCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
rangeCase o = do
  n <- field o "name"
  bytes <- field o "bytes" >>= unhex
  let decoded = decodeRange bytes
      (o', problems) = results o
        [ ("range", maybe Null (\r -> object ["newest" .= newest r, "oldest" .= oldest r]) decoded)
        , ("round_trip", Bool (fmap encodeRange decoded == Just bytes))
        ]
  pure (n, o', problems)

logCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
logCase o = do
  n <- field o "name"
  bytes <- field o "bytes" >>= unhex
  let decoded = decodeLog bytes
      (o', problems) = results o
        [ ("log", maybe Null (Aeson.toJSON . map entryJson) decoded)
        , ("round_trip", Bool (fmap encodeLog decoded == Just bytes))
        ]
  pure (n, o', problems)

entryJson :: Entry -> Value
entryJson e = object ["time" .= time e, "peer" .= hex (peer e), "message_id" .= messageId e, "body" .= bodyJson (body e)]
  where
    bodyJson = \case
      Text action text        -> tagged "text" ["action" .= action, "text" .= text]
      Shared (FileKind k) fid -> tagged "shared" ["kind" .= k, "id" .= hex fid]

-- Transfers

-- | The peer of every case.
type Peer = ()

-- | Maximum payload per lossy group packet (largest custom packet minus 4).
maxData :: Int
maxData = 1369

transferCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
transferCase = steps (new 0 maxData (mkStdGen 0)) $ \s t ->
  fmap (map outputJson . joined) <$> runStep s t

-- | Run the steps of a case from this state. Steps with @out@ check the
-- outputs.
steps :: st -> (Aeson.Object -> st -> Either String (st, [Value])) -> Aeson.Object -> Either String (Text, Aeson.Object, [String])
steps st0 run o = do
  name <- field o "name"
  given <- field o "steps"
  (_, done) <- foldM step (st0, []) (zip [1 :: Int ..] given)
  pure (name, KeyMap.insert "steps" (Array (Vector.fromList [Object s | (s, _) <- reverse done])) o, concat [ps | (_, ps) <- reverse done])
  where
    step (st, done) (i, s) = do
      (st', outs) <- run s st
      let (s', problems) = case KeyMap.lookup "out" s of
            Nothing -> (s, [])
            Just _  -> results s [("out", Array (Vector.fromList outs))]
      pure (st', (s', map (("step " <> show i <> ": ") <>) problems) : done)

-- | Run one step of a case.
runStep :: Aeson.Object -> Transfers Peer -> Either String (Transfers Peer, [Output Peer])
runStep s t = do
  at <- field s "at"
  let go f = Right (f t)
  case KeyMap.keys (KeyMap.delete "at" (KeyMap.delete "out" (KeyMap.delete "seqs" s))) of
    ["receive"] -> do
      packet <- field s "receive" >>= parseEither packetFrom
      sequs <- parseEither (.:? "seqs") s
      case (packet, sequs) of
        (_, Nothing) -> go (receive at () packet)
        (Data tid _ bytes, Just [from, to]) ->
          Right (foldl (\(t', outs) sequ -> (outs <>) <$> receive at () (Data tid sequ bytes) t') (t, []) [from :: Word16 .. to])
        _ -> Left "Only a data packet takes seqs, as [first, last]"
    ["start"]   -> do
      f <- field s "start"
      k <- field f "kind"
      fid <- field f "id" >>= unhex
      bytes <- field f "data" >>= unhex
      let source off len = BS.take len (BS.drop (fromIntegral off) bytes)
      Right (maybe (t, []) snd (start at () (FileKind k) fid (fromIntegral (BS.length bytes)) source t))
    ["accept"]  -> field s "accept" >>= \tid -> go (accept at () tid)
    ["decline"] -> field s "decline" >>= \tid -> go ((, []) . decline () tid)
    ["tick"]    -> go (tick at)
    ["leave"]   -> go (leave ())
    other       -> Left ("A step does one thing, not " <> show other)

-- | Merge consecutive 'Got' outputs into a single contiguous chunk.
joined :: [Output Peer] -> [Output Peer]
joined = \case
  Got p i off a : Got _ j off' b : rest
    | i == j && off' == off + fromIntegral (BS.length a) -> joined (Got p i off (a <> b) : rest)
  o : rest -> o : joined rest
  [] -> []

outputJson :: Output Peer -> Value
outputJson = \case
  Send _ p                        -> object ["send" .= packetJson p]
  Offered _ t (FileKind k) i size -> tagged "offered" ["transfer" .= t, "kind" .= k, "id" .= hex i, "size" .= size]
  Got _ t off bytes               -> tagged "got" ["transfer" .= t, "offset" .= off, "data" .= hex bytes]
  Received _ t ok                 -> tagged "received" ["transfer" .= t, "ok" .= ok]
  Sent _ t ok                     -> tagged "sent" ["transfer" .= t, "ok" .= ok]

-- Swarm

swarmCase :: Aeson.Object -> Either String (Text, Aeson.Object, [String])
swarmCase = steps (Swarm.empty (mkStdGen 0)) swarmStep

-- | Run one step of a swarm case.
swarmStep :: Aeson.Object -> Swarm Text -> Either String (Swarm Text, [Value])
swarmStep s w = do
  at <- field s "at"
  case KeyMap.keys (KeyMap.delete "at" (KeyMap.delete "out" s)) of
    ["download"] -> fileOfPeer "download" >>= \(p, fid) -> pure (Swarm.download p fid w, [])
    ["learn"]    -> fileOfPeer "learn" >>= \(p, fid) -> pure (Swarm.learn p fid w, [])
    ["fetch"]    -> infoIn "fetch" >>= \inf -> pure (Swarm.fetch inf w, [])
    ["share"]    -> infoIn "share" >>= \inf -> pure (Swarm.share (Info.hash inf) inf w, [])
    ["pause"]    -> field s "pause" >>= unhex >>= \fid -> pure (Swarm.pause fid w, [])
    ["heard"]    -> do
      f <- field s "heard"
      p <- field f "peer"
      packet <- field f "packet" >>= parseEither packetFrom
      outs (Swarm.heard p packet w)
    ["wants"]    -> do
      packet <- field s "wants" >>= parseEither packetFrom
      let wanted (fid, n) = object ["id" .= hex fid, "chunk" .= n]
      pure (w, [object ["wants" .= maybe Null wanted (Swarm.wants packet w)]])
    ["offered"]  -> do
      f <- field s "offered"
      p <- field f "peer"
      tid <- field f "transfer"
      k <- field f "kind"
      fid <- field f "id" >>= unhex
      fileSize <- field f "size"
      let (taken, w') = Swarm.offered p tid (FileKind k) fid fileSize w
      pure (w', [object ["take" .= taken]])
    ["got"]      -> do
      f <- field s "got"
      p <- field f "peer"
      tid <- field f "transfer"
      bytes <- field f "data" >>= unhex
      pure (Swarm.got p tid bytes w, [])
    ["received"] -> do
      f <- field s "received"
      p <- field f "peer"
      tid <- field f "transfer"
      ok <- field f "ok"
      outs (Swarm.received p tid ok w)
    ["tick"]     -> outs (Swarm.tick at w)
    ["joined"]   -> pure (Swarm.joined at w, [])
    ["leave"]    -> field s "leave" >>= \p -> pure (Swarm.leave p w, [])
    other        -> Left ("A step does one thing, not " <> show other)
  where
    outs (w', os) = Right (w', map swarmJson os)
    fileOfPeer key = do
      f <- field s key
      (,) <$> field f "peer" <*> (field f "id" >>= unhex)
    infoIn key = field s key >>= unhex >>= maybe (Left "Not an info") Right . Info.decode

swarmJson :: Swarm.Output Text -> Value
swarmJson = \case
  Swarm.Send p packet     -> tagged "send" ["peer" .= p, "packet" .= packetJson packet]
  Swarm.SendAll packet    -> object ["send_all" .= packetJson packet]
  Swarm.Learned fid inf   -> tagged "learned" ["id" .= hex fid, "info" .= infoJson inf]
  Swarm.Chunk fid n bytes -> tagged "chunk" ["id" .= hex fid, "index" .= n, "data" .= hex bytes]
  Swarm.Finished fid      -> tagged "finished" ["id" .= hex fid]

