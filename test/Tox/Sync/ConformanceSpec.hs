{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
-- | Runs the conformance cases in @test/conformance@ shared across all Tox.Sync
-- implementations. If @BLESS=1@ is set, this writes our actual outputs back
-- into the JSON files instead of asserting.
module Tox.Sync.ConformanceSpec (spec) where

import           Control.Monad          (forM, forM_, unless)
import           Data.Aeson             (Value (..), (.=))
import qualified Data.Aeson             as Aeson
import qualified Data.Aeson.Key         as Key
import qualified Data.Aeson.KeyMap      as KeyMap
import           Data.Bits              (shiftL, shiftR, xor)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy   as BL
import           Data.Either            (fromRight)
import           Data.Int               (Int64)
import           Data.IORef
import           Data.List              (sortOn)
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (fromMaybe, isJust, mapMaybe)
import           Data.Schema.Codec      (Since (..), Unrecognised (..))
import qualified Data.Schema.Codec      as Codec
import           Data.Scientific        (toBoundedInteger)
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import qualified Data.Vector            as Vector
import           Data.Word              (Word64, Word8)
import           System.Directory       (doesFileExist)
import           System.Environment     (lookupEnv)
import           Test.Hspec             hiding (after, before)

import           Tox.Sync.Account
import           Tox.Sync.Event
import qualified Tox.Sync.Fact          as Fact
import           Tox.Sync.Fact          hiding (Value)
import           Tox.Sync.Frame
import           Tox.Sync.Histories     (at)
import           Tox.Sync.Id
import           Tox.Sync.Pairing
import           Tox.Sync.Preview
import           Tox.Sync.Protocol
import           Tox.Sync.Replica
import           Tox.Sync.Session
import           Tox.Sync.Setting
import           Tox.Sync.Store
import qualified Tox.Sync.Wake          as Wake

-- | Upper bound on session rounds to prevent infinite loops in tests.
maxRounds :: Int
maxRounds = 1000

spec :: Spec
spec = do
  cases "codec" codec
  cases "state" state
  cases "store" store'
  cases "session" session
  cases "wake" wake
  cases "preview" previews
  cases "view" viewCases
  cases "view_random" viewRandom
  cases "home" homeCases
  cases "device" deviceCases

-- | Mode and accumulated problems for a conformance file run.
data Run = Run
  { runBless    :: Bool
  , runFailures :: IORef [String]
  }

-- | Search paths for conformance JSON files (Bazel runfiles or package root).
conformanceDirs :: [FilePath]
conformanceDirs = ["hs-toxsync/test/conformance", "test/conformance"]

cases :: String -> (Run -> Value -> IO (Value, [(Text, [String])])) -> Spec
cases file run = describe file $ do
  found <- runIO (readCases conformanceDirs)
  bless <- runIO (isJust <$> lookupEnv "BLESS")
  case found of
    Left e -> it "reads" (expectationFailure e)
    Right (filePath, json)
      | bless -> it "blesses" $ do
          ref <- newIORef []
          (blessed, byCase) <- run (Run True ref) json
          let probs = [Text.unpack n <> ": " <> p | (n, ps) <- byCase, p <- ps]
          unless (null probs) (expectationFailure (unlines probs))
          blessInto filePath blessed
      | otherwise -> do
          (_, byCase) <- runIO $ do
            ref <- newIORef []
            run (Run False ref) json
          forM_ byCase $ \(name, fs) ->
            it (Text.unpack name) $ unless (null fs) (expectationFailure (unlines fs))
  where
    readCases (dir : rest) = doesFileExist (path dir) >>= \case
      True  -> fmap (path dir,) <$> Aeson.eitherDecodeFileStrict (path dir)
      False -> readCases rest
    readCases [] = pure (Left ("No " <> file <> ".json in " <> show conformanceDirs))
    path dir = dir <> "/" <> file <> ".json"
    -- Under @bazel run@, we actually want to write the file in the workspace,
    -- not in the runfiles.
    blessInto filePath blessed = do
      workspace <- lookupEnv "BUILD_WORKSPACE_DIRECTORY"
      let target = maybe filePath (\w -> w <> "/hs-toxsync/test/conformance/" <> file <> ".json") workspace
      BS.writeFile target (Text.encodeUtf8 (pretty 0 0 False blessed <> "\n"))

-- | Run one named case with its own failure list.
runCase :: Run -> Text -> (Run -> IO a) -> IO (a, (Text, [String]))
runCase r name action = do
  ref <- newIORef []
  res <- action r { runFailures = ref }
  fs <- reverse <$> readIORef ref
  pure (res, (name, fs))

-- | Compare @actual@ against @case[key]@. In @BLESS=1@ mode, write the
-- re-labelled @actual@ back into @case[key]@.
expect :: Run -> Labels -> Text -> Value -> Value -> IO Value
expect r labels key c actual
  | runBless r = pure (setField key (unresolve labels actual) c)
  | otherwise  = do
      check r (Text.unpack key) (resolve labels (c ! key)) actual
      pure c

-- | Update an array field in a JSON object by mapping an action over its items.
mapField :: Text -> (Value -> IO (Value, [a])) -> Value -> IO (Value, [a])
mapField key f (Object o) = case KeyMap.lookup (Key.fromText key) o of
  Just (Array xs) -> do
    done <- mapM f (Vector.toList xs)
    let xs' = Array (Vector.fromList (map fst done))
    pure (Object (KeyMap.insert (Key.fromText key) xs' o), concatMap snd done)
  _ -> pure (Object o, [])
mapField _ _ v = pure (v, [])

setField :: Text -> Value -> Value -> Value
setField key val (Object o) = Object (KeyMap.insert (Key.fromText key) val o)
setField _ _ v              = v

-- | Something that happens in a wake case.
data WakeStep
  = Given Value
  | Answer Wake.Push Wake.Outcome
    -- ^ The push service answers a push.

-- | State of the home in a wake case.
data WakeHome = WakeHome
  { wakeStore   :: EventStore
  , wakeAlerts  :: Wake.Alerts
  , wakeSteps   :: [(Int64, WakeStep)]
    -- ^ Remaining steps in order.
  , wakeAnswers :: [Value]
    -- ^ The answers to the next pushes.
  }

-- | Run the wake conformance cases. Time moves to the next step or to the next
-- time that something is due.
wake :: Run -> Value -> IO (Value, [(Text, [String])])
wake r file = mapField "pushes" one file
  where
    base = labelsOf file
    defaults = file ! "defaults"
    friends = [graph (resolve base (String ("$" <> Key.toText k))) | Object gs <- [file ! "graphs"], (k, g) <- KeyMap.toList gs, fst (variant g) == "friend"]
    one c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        (p, labels, c1) <- pool r' base defaults c
        let keys k = map pk (items (resolve labels (c1 ! k)))
            devices = if c1 ! "devices" == Null then [pk (resolve labels "%phone")] else keys "devices"
            register alerts device = Wake.register device (device `elem` keys "in_session") alerts
            home = WakeHome
              { wakeStore = emptyStore
              , wakeAlerts = foldl register (Wake.noAlerts (pk (resolve labels "%me"))) devices
              , wakeSteps = sortOn fst (concatMap (timed p) (items (c1 ! "steps")))
              , wakeAnswers = items (c1 ! "answers") }
            actual = Array $ Vector.fromList
              [ obj [("at", Aeson.toJSON ms), ("device", pkJson device), ("chat", graphJson g), ("events", idsJson es)]
              | (ms, Wake.Push device g es) <- play p labels maxRounds 0 home ]
        expect r' labels "pushes" c1 actual
      pure (c', [res])

    -- Get the steps with their times. The members of a chain come one by one.
    timed p step = case step of
      Object o | String name <- step ! "recorded", Just members <- Map.lookup name (poolChains p) ->
        [ (int (step ! "at") + i * int (step ! "every"), Given (Object (KeyMap.insert "recorded" (String label) o)))
        | (i, label) <- zip [0 ..] members ]
      _ -> [(int (step ! "at"), Given step)]

    play :: Pool -> Labels -> Int -> Int64 -> WakeHome -> [(Int64, Wake.Push)]
    play _ _ 0 _ _ = error "The pushes never end"
    play p labels n before home = case map fst (take 1 (wakeSteps home)) <> maybe [] (pure . timeMillis) (Wake.next (wakeAlerts home)) of
      []    -> []
      times -> map ((,) ms) pushes <> play p labels (n - 1) ms (foldl (sent ms) home' { wakeAlerts = alerts } pushes)
        where
          ms = max before (minimum times)
          (steps, later) = span ((<= ms) . fst) (wakeSteps home)
          home' = foldl (happen p labels (at ms)) home { wakeSteps = later } (map snd steps)
          (pushes, alerts) = Wake.due (at ms) (wakeAlerts home')

    -- Hand a push the next answer, now or later.
    sent :: Int64 -> WakeHome -> Wake.Push -> WakeHome
    sent ms home pushed = case (late, outcomeOf (if late == Null then answer' else late ! "answer")) of
      (_, Nothing)         -> home'
      (Null, Just outcome) -> home' { wakeAlerts = Wake.sent pushed outcome (at ms) (wakeAlerts home) }
      (_, Just outcome)    ->
        let time' = ms + int (late ! "after")
            (before, after) = span ((<= time') . fst) (wakeSteps home)
        in home' { wakeSteps = before <> [(time', Answer pushed outcome)] <> after }
      where
        (answer', rest) = case wakeAnswers home of
          []     -> ("accepted", [])
          a : as -> (a, as)
        late = answer' ! "late"
        home' = home { wakeAnswers = rest }

    outcomeOf v = case variant v of
      ("accepted", _) -> Just Wake.Accepted
      ("gone", _)     -> Just Wake.Gone
      ("failed", ms)  -> Just (Wake.Failed (optional' int ms))
      ("none", _)     -> Nothing
      other           -> error ("Not an answer: " <> show other)

    happen :: Pool -> Labels -> Time -> WakeHome -> WakeStep -> WakeHome
    happen _ _ now home (Answer pushed outcome) = home { wakeAlerts = Wake.sent pushed outcome now (wakeAlerts home) }
    happen p labels now home (Given step) = case actionOf ["at", "every", "muted"] step of
      ("recorded", label)
        | [bs] <- poolBytes p (text label), Right (i, store) <- insert bs (wakeStore home) ->
            let priority
                  | step ! "muted" == Bool True = Wake.Muted
                  | maybe False ((`elem` friends) . eventGraph) (lookupEvent i store) = Wake.Friend
                  | otherwise = Wake.Group
            in home { wakeStore = store, wakeAlerts = Wake.recorded store i priority now (wakeAlerts home) }
      ("heads", h)             -> change (Wake.received (wakeStore home) (device h) (messageOf (tagged "heads" (resolve labels h))))
      ("summary", s)           -> change (Wake.received (wakeStore home) (device s) (summary (poolStore p (s ! "store"))))
      ("session_started", who) -> change (Wake.sessionStarted (pk (resolve labels who)) now)
      ("session_ended", who)   -> change (Wake.sessionEnded (pk (resolve labels who)))
      ("used", who)            -> change (Wake.used (pk (resolve labels who)) now)
      ("answered", call)       -> change (Wake.answered (eventId (resolve labels call)))
      other                    -> error ("Not a step: " <> show other)
      where
        change f = home { wakeAlerts = f (wakeAlerts home) }
        device v = pk (resolve labels (v ! "device"))

previews :: Run -> Value -> IO (Value, [(Text, [String])])
previews r file = mapField "previews" one file
  where
    one c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        let record = previewRecord (previewOf (c ! "preview"))
            message = BS.dropWhileEnd (== 0) record
        check r' "size" (Aeson.toJSON recordSize) (Aeson.toJSON (BS.length record))
        c1 <- expect r' noLabels "bytes" c (hex message)
        -- The last byte is the delimiter.
        expect r' noLabels "shown" c1 (either (const "error") previewJson (Codec.decode (BS.dropEnd 1 message)))
      pure (c', [res])
    previewOf j = Preview
      { previewAccount = pk (j ! "account")
      , previewGraph = graph (j ! "graph")
      , previewEvent = eventId (j ! "event")
      , previewChat = text (j ! "chat")
      , previewLines = [Line (int (l ! "kind")) (text (l ! "sender")) (text (l ! "text")) (at (int (l ! "time") :: Int64)) (flag (l ! "video")) | l <- items (j ! "lines")]
      , previewUnread = int (j ! "unread") }
    previewJson p = obj
      [ ("account", pkJson (previewAccount p)), ("graph", graphJson (previewGraph p)), ("event", idJson (previewEvent p))
      , ("chat", String (previewChat p)), ("lines", Array (Vector.fromList (map lineJson (previewLines p)))), ("unread", Aeson.toJSON (previewUnread p)) ]
    lineJson (Line kind sender body time' video) =
      obj [("kind", Aeson.toJSON kind), ("sender", String sender), ("text", String body), ("time", Aeson.toJSON (timeMillis time')), ("video", Bool video)]

check :: Run -> String -> Value -> Value -> IO ()
check r what expected actual = unless (canonical expected == canonical actual) $
  modifyIORef (runFailures r) (\fs -> (what <> "\n  expected " <> Text.unpack (canonical expected) <> "\n  actual   " <> Text.unpack (canonical actual)) : fs)

sorted :: [Value] -> Value
sorted = Array . Vector.fromList . sortOn canonical

-- Canonical & prettier-compatible JSON printing.

encodeJson :: Value -> Text
encodeJson = Text.decodeUtf8 . BL.toStrict . Aeson.encode

sortedFields :: Aeson.Object -> [(Text, Value)]
sortedFields o = sortOn fst [(Key.toText k, v) | (k, v) <- KeyMap.toList o]

canonical :: Value -> Text
canonical = \case
  Object o -> "{" <> Text.intercalate "," [encodeJson (String k) <> ":" <> canonical v | (k, v) <- sortedFields o] <> "}"
  Array a  -> "[" <> Text.intercalate "," (map canonical (Vector.toList a)) <> "]"
  v        -> encodeJson v

inline :: Value -> Text
inline = \case
  Object o
    | KeyMap.null o -> "{}"
    | otherwise -> "{ " <> Text.intercalate ", " [encodeJson (String k) <> ": " <> inline v | (k, v) <- sortedFields o] <> " }"
  Array a -> "[" <> Text.intercalate ", " (map inline (Vector.toList a)) <> "]"
  v -> encodeJson v

-- | Print JSON like prettier (80-column width, sorted keys) so restyled
-- doesn't change blessed files.
pretty :: Int -> Int -> Bool -> Value -> Text
pretty indent col comma j
  | not mustBreak && col + Text.length line + (if comma then 1 else 0) <= 80 = line
  | Object o <- j, not (KeyMap.null o) =
      let fields = sortedFields o
          total = length fields
          render (i, (k, v)) =
            let prefix = pad (indent + 2) <> encodeJson (String k) <> ": "
                c = i + 1 < total
            in prefix <> pretty (indent + 2) (Text.length prefix) c v <> (if c then ",\n" else "\n")
      in "{\n" <> Text.concat (map render (zip [0 ..] fields)) <> pad indent <> "}"
  | Array a <- j, not (Vector.null a) =
      let xs = Vector.toList a
          total = length xs
          render (i, item) =
            let c = i + 1 < total
            in pad (indent + 2) <> pretty (indent + 2) (indent + 2) c item <> (if c then ",\n" else "\n")
      in "[\n" <> Text.concat (map render (zip [0 ..] xs)) <> pad indent <> "]"
  | otherwise = line
  where
    line = inline j
    pad n = Text.replicate n " "
    many (Object o) = KeyMap.size o > 1
    many (Array xs) = Vector.length xs > 1
    many _          = False
    sameKind (Object _) (Object _) = True
    sameKind (Array _) (Array _)   = True
    sameKind _ _                   = False
    mustBreak = case j of
      Array xs | Vector.length xs > 1 ->
        let first = Vector.head xs
        in all (\item -> many item && sameKind item first) (Vector.toList xs)
      _ -> False

-- JSON access helpers.

(!) :: Value -> Text -> Value
Object o ! k = fromMaybe Null (KeyMap.lookup (Key.fromText k) o)
_ ! _        = Null

items :: Value -> [Value]
items (Array a) = Vector.toList a
items _         = []

text :: Value -> Text
text (String t) = t
text v          = error ("Not text: " <> show v)

int :: (Integral a, Bounded a) => Value -> a
int (Number n) | Just i <- toBoundedInteger n = i
int v = error ("Not an integer: " <> show v)

flag :: Value -> Bool
flag (Bool b) = b
flag v        = error ("Not a flag: " <> show v)

bytes :: Value -> BS.ByteString
bytes v = either error id (Base16.decode (Text.encodeUtf8 (text v)))

hex :: BS.ByteString -> Value
hex = String . Text.decodeUtf8 . Base16.encode

optional' :: (Value -> a) -> Value -> Maybe a
optional' _ Null = Nothing
optional' f v    = Just (f v)

-- | Parse a fieldless tag or a one-key object.
variant :: Value -> (Text, Value)
variant (String t) = (t, Null)
variant (Object o) | [(k, v)] <- KeyMap.toList o = (Key.toText k, v)
variant v = error ("Not a variant: " <> show v)

tagged :: Text -> Value -> Value
tagged k v = Aeson.object [Key.fromText k .= v]

obj :: [(Text, Value)] -> Value
obj = Aeson.object . map (\(k, v) -> Key.fromText k .= v)

-- JSON encoding and decoding for domain values.

pk :: Value -> PublicKey
pk = PublicKey . bytes

pkJson :: PublicKey -> Value
pkJson (PublicKey k) = hex k

held :: Value -> HeldAccount
held a = HeldAccount (pk (a ! "account")) (text (a ! "name")) (flag (a ! "home"))

heldJson :: [HeldAccount] -> Value
heldJson accounts = Array (Vector.fromList
  [ obj [("account", pkJson k), ("name", String name), ("home", Bool home)] | HeldAccount k name home <- accounts ])

eventId :: Value -> EventId
eventId = EventId . bytes

idJson :: EventId -> Value
idJson (EventId i) = hex i

ids :: Value -> [EventId]
ids = map eventId . items

idsJson :: [EventId] -> Value
idsJson = Array . Vector.fromList . map idJson

graph :: Value -> GraphId
graph = GraphId . bytes

graphJson :: GraphId -> Value
graphJson (GraphId g) = hex g

blobJson :: Maybe BlobId -> Value
blobJson = maybe Null (\(BlobId b) -> hex b)

blob :: Value -> Maybe BlobId
blob = optional' (BlobId . bytes)

chatOf :: Value -> ChatId
chatOf v = case variant v of
  ("group", i)      -> GroupChat (bytes i)
  ("conference", i) -> ConferenceChat (bytes i)
  other             -> error ("Not a chat: " <> show other)

chatJson :: ChatId -> Value
chatJson (GroupChat i)      = tagged "group" (hex i)
chatJson (ConferenceChat i) = tagged "conference" (hex i)

subjectOf :: Value -> Subject
subjectOf v = case variant v of
  ("account", _) -> AccountSubject
  ("friend", k)  -> FriendSubject (pk k)
  ("chat", c)    -> ChatSubject (chatOf c)
  ("peer", p)    -> PeerSubject (chatOf (p ! "chat")) (pk (p ! "pk"))
  other          -> error ("Not a subject: " <> show other)

subjectJson :: Subject -> Value
subjectJson = \case
  AccountSubject  -> "account"
  FriendSubject k -> tagged "friend" (pkJson k)
  ChatSubject c   -> tagged "chat" (chatJson c)
  PeerSubject c k -> tagged "peer" (obj [("chat", chatJson c), ("pk", pkJson k)])

-- | Look up an enum value by its ordered JSON name.
named :: (Enum e, Bounded e) => [Text] -> Value -> e
named names v = case lookup (text v) (zip names [minBound ..]) of
  Just e  -> e
  Nothing -> error ("Not a name: " <> show v)

nameOf :: Enum e => [Text] -> e -> Value
nameOf names e = String (names !! fromEnum e)

statuses, connections, roles, privacies, voiceStates, encodings :: [Text]
statuses = ["online", "away", "busy"]
connections = ["none", "tcp", "udp"]
roles = ["founder", "moderator", "user", "observer"]
privacies = ["public", "private"]
voiceStates = ["everyone", "moderators", "founder"]
encodings = ["original", "qoi"]

valueOf :: Value -> Fact.Value
valueOf j = case variant j of
  ("name", v) -> Name (text v)
  ("status_message", v) -> StatusMessage (text v)
  ("status", v) -> Status (named statuses v)
  ("connection", v) -> ConnectionValue (named connections v)
  ("typing", v) -> Typing (flag v)
  ("topic", v) -> Topic (text v)
  ("role", v) -> RoleValue (named roles v)
  ("privacy", v) -> PrivacyValue (named privacies v)
  ("peer_limit", v) -> PeerLimit (int v)
  ("password", v) -> Password (text v)
  ("topic_lock", v) -> TopicLock (flag v)
  ("voice_state", v) -> VoiceStateValue (named voiceStates v)
  ("joined", v) -> Joined (flag v)
  ("self_name", v) -> SelfName (text v)
  ("present", v) -> Present (flag v)
  ("address", v) -> Address (bytes v)
  ("call", v) -> CallValue $ case variant v of
    ("none", _)     -> NoCall
    ("ringing", r)  -> Ringing (flag (r ! "video"))
    ("answered", _) -> Answered
    other           -> error ("Not a call: " <> show other)
  ("call_relay", v) -> CallRelay (flag v)
  ("self_key", v) -> SelfKey (pk v)
  ("avatar", v) -> Avatar (blob v)
  ("last_online", v) -> LastOnline (int v)
  other -> error ("Not a value: " <> show other)

valueJson :: Fact.Value -> Value
valueJson = \case
  Name t -> tagged "name" (String t)
  StatusMessage t -> tagged "status_message" (String t)
  Status s -> tagged "status" (nameOf statuses s)
  ConnectionValue c -> tagged "connection" (nameOf connections c)
  Typing b -> tagged "typing" (Bool b)
  Topic t -> tagged "topic" (String t)
  RoleValue r -> tagged "role" (nameOf roles r)
  PrivacyValue p -> tagged "privacy" (nameOf privacies p)
  PeerLimit n -> tagged "peer_limit" (Aeson.toJSON n)
  Password t -> tagged "password" (String t)
  TopicLock b -> tagged "topic_lock" (Bool b)
  VoiceStateValue s -> tagged "voice_state" (nameOf voiceStates s)
  Joined b -> tagged "joined" (Bool b)
  SelfName t -> tagged "self_name" (String t)
  Present b -> tagged "present" (Bool b)
  Address a -> tagged "address" (hex a)
  CallValue c -> tagged "call" $ case c of
    NoCall    -> "none"
    Ringing v -> tagged "ringing" (obj [("video", Bool v)])
    Answered  -> "answered"
  CallRelay b -> tagged "call_relay" (Bool b)
  SelfKey k -> tagged "self_key" (pkJson k)
  Avatar b -> tagged "avatar" (blobJson b)
  LastOnline t -> tagged "last_online" (Aeson.toJSON t)
  UnknownValue (Unrecognised k _) -> tagged "unknown" (Aeson.toJSON k)

factJson :: (Subject, Fact.Value) -> Value
factJson (s, v) = Array (Vector.fromList [subjectJson s, valueJson v])

factOf :: Value -> (Subject, Fact.Value)
factOf v = case items v of
  [s, x] -> (subjectOf s, valueOf x)
  _      -> error ("Not a fact: " <> show v)

scopeOf :: Value -> Scope
scopeOf v = case variant v of
  ("account", _)      -> AccountScope
  ("conversation", g) -> ConversationScope (graph g)
  other               -> error ("Not a scope: " <> show other)

scopeJson :: Scope -> Value
scopeJson = \case
  AccountScope        -> "account"
  ConversationScope g -> tagged "conversation" (graphJson g)
  UnknownScope (Unrecognised t _) -> tagged "unknown" (Aeson.toJSON t)

settingOf :: Value -> Setting
settingOf v = case variant v of
  ("mute", m)           -> Mute (optional' (\j -> at (int j :: Int64)) (m ! "until")) (flag (m ! "mentions"))
  ("picture_format", f) -> PictureFormat (Pictures (named encodings f))
  other                 -> error ("Not a setting: " <> show other)

settingJson :: Setting -> Value
settingJson = \case
  Mute end mentions -> tagged "mute" (obj [("until", maybe Null (Aeson.toJSON . timeMillis) end), ("mentions", Bool mentions)])
  PictureFormat (Pictures f) -> tagged "picture_format" (nameOf encodings f)
  UnknownSetting (Unrecognised k _) -> tagged "unknown" (Aeson.toJSON k)

kindOf :: Value -> MessageKind
kindOf "action" = Action
kindOf "normal" = Normal
kindOf v        = error ("Not a message kind: " <> show v)

kindJson :: MessageKind -> Value
kindJson Action = "action"
kindJson Normal = "normal"

chatKindOf :: Value -> ChatKind
chatKindOf "group"      = GroupKind
chatKindOf "conference" = ConferenceKind
chatKindOf v            = error ("Not a chat kind: " <> show v)

chatKindJson :: ChatKind -> Value
chatKindJson GroupKind      = "group"
chatKindJson ConferenceKind = "conference"

contentOf :: Value -> Content
contentOf j = case variant j of
  ("received", c) -> Received (optional' pk (c ! "from")) (text (c ! "sender")) (bytes (c ! "message")) (kindOf (c ! "kind"))
  ("send", c) -> Send (text (c ! "sender")) (bytes (c ! "message")) (kindOf (c ! "kind"))
  ("sent", c) -> Sent (eventId (c ! "intent"))
  ("delivered", c) -> Delivered (eventId (c ! "intent"))
  ("notice", c) -> Notice (text (c ! "text"))
  ("file", c) -> File (text (c ! "sender")) (optional' (Bytes32 . bytes) (c ! "file_id")) (text (c ! "name")) (int (c ! "size"))
                   (flag (c ! "incoming")) (Since (blob (c ! "blob")))
  ("file_ended", c) -> FileEnded (eventId (c ! "file")) (flag (c ! "ok")) (Since (blob (c ! "blob")))
  ("file_answered", c) -> FileAnswered (eventId (c ! "file")) (flag (c ! "accepted"))
  ("call", c) -> CallStarted (text (c ! "sender")) (flag (c ! "incoming")) (flag (c ! "video"))
  ("call_ended", c) -> CallEnded (eventId (c ! "call")) (optional' int (c ! "duration")) (Since (flag (c ! "declined")))
  ("want_friend", c) -> WantFriend (pk (c ! "pk")) (optional' text (c ! "request_message")) (Since (optional' int (c ! "nospam")))
  ("unwant_friend", c) -> UnwantFriend (pk (c ! "pk"))
  ("read_up_to", c) -> ReadUpTo (graph (c ! "graph")) (eventId (c ! "event")) (int (c ! "rank"))
  ("friend_request", c) -> FriendRequest (pk (c ! "pk")) (text (c ! "message"))
  ("merge_chat", c) -> MergeChat (chatOf (c ! "chat")) (pk (c ! "bot")) (chatOf (c ! "into")) (pk (c ! "into_bot")) (flag (c ! "merged"))
  ("relay_bot", c) -> RelayBot (chatOf (c ! "chat")) (pk (c ! "bot")) (flag (c ! "relays"))
  ("fact", c) -> FactContent (subjectOf (c ! "subject")) (valueOf (c ! "value"))
  ("want", c) -> Wish (subjectOf (c ! "subject")) (valueOf (c ! "value"))
  ("chat_invite", c) -> ChatInvite (pk (c ! "from")) (chatKindOf (c ! "kind")) (text (c ! "name")) (bytes (c ! "invite"))
  ("answer_invite", c) -> AnswerInvite (eventId (c ! "invite")) (flag (c ! "join")) (Since (optional' text (c ! "password")))
  ("invite_joined", c) -> InviteJoined (eventId (c ! "invite")) (optional' chatOf (c ! "chat")) (Since (flag (c ! "needs_password")))
  ("setting", c) -> SettingContent (scopeOf (c ! "scope")) (kept (settingOf (c ! "setting")))
  ("clear_setting", c) -> ClearSetting (scopeOf (c ! "scope")) (int (c ! "kind"))
  ("received_privately", c) -> ReceivedPrivately (pk (c ! "from")) (text (c ! "sender")) (bytes (c ! "message")) (kindOf (c ! "kind"))
  ("send_privately", c) -> SendPrivately (pk (c ! "to")) (text (c ! "sender")) (bytes (c ! "message")) (kindOf (c ! "kind"))
  ("peer_joined", c) -> PeerJoined (pk (c ! "peer")) (text (c ! "name"))
  ("peer_left", c) -> PeerLeft (pk (c ! "peer")) (text (c ! "name"))
  ("peer_renamed", c) -> PeerRenamed (pk (c ! "peer")) (text (c ! "old")) (text (c ! "name"))
  ("topic_set", c) -> TopicSet (optional' pk (c ! "by")) (text (c ! "name")) (text (c ! "topic"))
  ("title_set", c) -> TitleSet (optional' pk (c ! "by")) (text (c ! "name")) (text (c ! "title"))
  ("moderated", c) -> Moderated (optional' pk (c ! "by")) (text (c ! "name")) (optional' pk (c ! "peer")) (text (c ! "peer_name"))
                        (optional' (named roles) (c ! "role"))
  ("refused", c) -> Refused (eventId (c ! "event")) (text (c ! "reason"))
  ("device", c) -> Device (pk (c ! "pk")) (text (c ! "name"))
  ("device_gone", c) -> DeviceGone (pk (c ! "pk"))
  ("new_chat", c) -> NewChat (chatKindOf (c ! "kind")) (text (c ! "name")) (named privacies (c ! "privacy"))
  ("join_chat", c) -> JoinChat (Bytes32 (bytes (c ! "chat_id"))) (optional' text (c ! "password"))
  ("invite_to_chat", c) -> InviteToChat (chatOf (c ! "chat")) (pk (c ! "friend"))
  ("chat_joined", c) -> ChatJoined (eventId (c ! "intent")) (optional' chatOf (c ! "chat"))
  ("push_endpoint", c) -> PushEndpoint (pk (c ! "device")) (text (c ! "url")) (bytes (c ! "key")) (bytes (c ! "auth")) (Since (flag (c ! "preview")))
  ("device_info", c) -> DeviceInfo (pk (c ! "device")) (text (c ! "app")) (text (c ! "host")) (text (c ! "os"))
    (map held (items (c ! "accounts")))
  other -> error ("Not content: " <> show other)

contentJson :: Content -> Value
contentJson = \case
  Received from sender message kind -> tagged "received" $
    obj [("from", maybe Null pkJson from), ("sender", String sender), ("message", hex message), ("kind", kindJson kind)]
  Send sender message kind -> tagged "send" $
    obj [("sender", String sender), ("message", hex message), ("kind", kindJson kind)]
  Sent i -> tagged "sent" (obj [("intent", idJson i)])
  Delivered i -> tagged "delivered" (obj [("intent", idJson i)])
  Notice t -> tagged "notice" (obj [("text", String t)])
  File sender fileId name size incoming (Since b) -> tagged "file" $ obj
    [ ("sender", String sender), ("file_id", maybe Null (\(Bytes32 i) -> hex i) fileId), ("name", String name)
    , ("size", Aeson.toJSON size), ("incoming", Bool incoming), ("blob", blobJson b) ]
  FileEnded file ok (Since b) -> tagged "file_ended" (obj [("file", idJson file), ("ok", Bool ok), ("blob", blobJson b)])
  FileAnswered file accepted -> tagged "file_answered" (obj [("file", idJson file), ("accepted", Bool accepted)])
  CallStarted sender incoming video -> tagged "call" $
    obj [("sender", String sender), ("incoming", Bool incoming), ("video", Bool video)]
  CallEnded call duration (Since declined) -> tagged "call_ended" $
    obj [("call", idJson call), ("duration", maybe Null Aeson.toJSON duration), ("declined", Bool declined)]
  WantFriend k message (Since nospam) -> tagged "want_friend" $
    obj [("pk", pkJson k), ("request_message", maybe Null String message), ("nospam", maybe Null Aeson.toJSON nospam)]
  UnwantFriend k -> tagged "unwant_friend" (obj [("pk", pkJson k)])
  ReadUpTo g i rank -> tagged "read_up_to" (obj [("graph", graphJson g), ("event", idJson i), ("rank", Aeson.toJSON rank)])
  FriendRequest k message -> tagged "friend_request" (obj [("pk", pkJson k), ("message", String message)])
  MergeChat c bot into intoBot merged -> tagged "merge_chat" $ obj
    [ ("chat", chatJson c), ("bot", pkJson bot), ("into", chatJson into), ("into_bot", pkJson intoBot)
    , ("merged", Bool merged) ]
  RelayBot c bot relays -> tagged "relay_bot" (obj [("chat", chatJson c), ("bot", pkJson bot), ("relays", Bool relays)])
  FactContent s v -> tagged "fact" (obj [("subject", subjectJson s), ("value", valueJson v)])
  Wish s v -> tagged "want" (obj [("subject", subjectJson s), ("value", valueJson v)])
  ChatInvite from kind name invite -> tagged "chat_invite" $
    obj [("from", pkJson from), ("kind", chatKindJson kind), ("name", String name), ("invite", hex invite)]
  AnswerInvite invite join (Since password) -> tagged "answer_invite" $
    obj [("invite", idJson invite), ("join", Bool join), ("password", maybe Null String password)]
  InviteJoined invite c (Since needsPassword) -> tagged "invite_joined" $
    obj [("invite", idJson invite), ("chat", maybe Null chatJson c), ("needs_password", Bool needsPassword)]
  SettingContent s setting -> tagged "setting" $
    obj [("scope", scopeJson s), ("setting", settingJson (keptValue setting))]
  ClearSetting s kind -> tagged "clear_setting" (obj [("scope", scopeJson s), ("kind", Aeson.toJSON kind)])
  ReceivedPrivately from sender message kind -> tagged "received_privately" $
    obj [("from", pkJson from), ("sender", String sender), ("message", hex message), ("kind", kindJson kind)]
  SendPrivately to sender message kind -> tagged "send_privately" $
    obj [("to", pkJson to), ("sender", String sender), ("message", hex message), ("kind", kindJson kind)]
  PeerJoined k name -> tagged "peer_joined" (obj [("peer", pkJson k), ("name", String name)])
  PeerLeft k name -> tagged "peer_left" (obj [("peer", pkJson k), ("name", String name)])
  PeerRenamed k old name -> tagged "peer_renamed" (obj [("peer", pkJson k), ("old", String old), ("name", String name)])
  TopicSet by name topic -> tagged "topic_set" $
    obj [("by", maybe Null pkJson by), ("name", String name), ("topic", String topic)]
  TitleSet by name title -> tagged "title_set" $
    obj [("by", maybe Null pkJson by), ("name", String name), ("title", String title)]
  Moderated by name k peerName role -> tagged "moderated" $ obj
    [ ("by", maybe Null pkJson by), ("name", String name), ("peer", maybe Null pkJson k), ("peer_name", String peerName)
    , ("role", maybe Null (nameOf roles) role) ]
  Refused i reason -> tagged "refused" (obj [("event", idJson i), ("reason", String reason)])
  Device k name -> tagged "device" (obj [("pk", pkJson k), ("name", String name)])
  DeviceGone k -> tagged "device_gone" (obj [("pk", pkJson k)])
  NewChat kind name privacy -> tagged "new_chat" $
    obj [("kind", chatKindJson kind), ("name", String name), ("privacy", nameOf privacies privacy)]
  JoinChat chatId password -> tagged "join_chat" (obj [("chat_id", (\(Bytes32 i) -> hex i) chatId), ("password", maybe Null String password)])
  InviteToChat c k -> tagged "invite_to_chat" (obj [("chat", chatJson c), ("friend", pkJson k)])
  ChatJoined intent c -> tagged "chat_joined" (obj [("intent", idJson intent), ("chat", maybe Null chatJson c)])
  PushEndpoint device url key auth (Since preview) -> tagged "push_endpoint" $
    obj [("device", pkJson device), ("url", String url), ("key", hex key), ("auth", hex auth), ("preview", Bool preview)]
  DeviceInfo device app host os accounts -> tagged "device_info" $
    obj [("device", pkJson device), ("app", String app), ("host", String host), ("os", String os), ("accounts", heldJson accounts)]
  UnknownContent (Unrecognised tag _) -> tagged "unknown" (Aeson.toJSON tag)

eventOf :: Value -> Event
eventOf e = Event (graph (e ! "graph")) (pk (e ! "author")) (ids (e ! "parents")) (int (e ! "rank"))
  (at (int (e ! "time") :: Int64)) (contentOf (e ! "content"))

eventJson :: Event -> Value
eventJson e = obj
  [ ("graph", graphJson (eventGraph e)), ("author", pkJson (eventAuthor e)), ("parents", idsJson (eventParents e))
  , ("rank", Aeson.toJSON (eventRank e)), ("time", Aeson.toJSON (timeMillis (eventTime e))), ("content", contentJson (eventContent e)) ]

decoded :: Either String Value -> Value
decoded = fromRight "error"

messageOf :: Value -> SessionMessage
messageOf j = case variant j of
  ("hello", m) -> Hello (ProtocolVersion (int (m ! "version"))) (Features (int (m ! "features")))
  ("summary", m) -> Summary [(graph g, HeadsDigest (bytes d)) | entry <- items m, [g, d] <- [items entry]]
  ("heads", m) -> Heads (graph (m ! "graph")) (ids (m ! "heads"))
  ("want", m) -> Want (ids m)
  ("events", m) -> Events (map bytes (items m))
  ("history", m) -> History (graph (m ! "graph")) (ids (m ! "before")) (int (m ! "limit"))
  ("want_blob", m) -> WantBlob (BlobId (bytes m))
  ("no_blob", m) -> NoBlob (BlobId (bytes m))
  ("facts", m) -> Facts (map factOf (items (m ! "facts"))) (flag (m ! "all"))
  ("call", m) -> Call (pk (m ! "friend")) $ case variant (m ! "action") of
    ("connect", c) -> Connect (flag (c ! "video"))
    ("hang_up", _) -> HangUp
    other          -> error ("Not a call action: " <> show other)
  ("read", m) -> Read [ReadMark (graph g) (int r) (eventId e) | entry <- items m, [g, r, e] <- [items entry]]
  other -> error ("Not a message: " <> show other)

messageJson :: SessionMessage -> Value
messageJson = \case
  Hello (ProtocolVersion version) (Features features) -> tagged "hello" (obj [("version", Aeson.toJSON version), ("features", Aeson.toJSON features)])
  Summary graphs -> tagged "summary" (Array (Vector.fromList [Array (Vector.fromList [graphJson g, hex d]) | (g, HeadsDigest d) <- graphs]))
  Heads g hs -> tagged "heads" (obj [("graph", graphJson g), ("heads", idsJson hs)])
  Want wanted -> tagged "want" (idsJson wanted)
  Events es -> tagged "events" (Array (Vector.fromList (map hex es)))
  History g before limit -> tagged "history" (obj [("graph", graphJson g), ("before", idsJson before), ("limit", Aeson.toJSON limit)])
  WantBlob (BlobId b) -> tagged "want_blob" (hex b)
  NoBlob (BlobId b) -> tagged "no_blob" (hex b)
  Facts facts everything -> tagged "facts" (obj [("facts", Array (Vector.fromList (map factJson facts))), ("all", Bool everything)])
  Call friend action -> tagged "call" $ obj
    [ ("friend", pkJson friend)
    , ("action", case action of
        Connect video -> tagged "connect" (obj [("video", Bool video)])
        HangUp        -> "hang_up") ]
  Read entries -> tagged "read" (Array (Vector.fromList [Array (Vector.fromList [graphJson g, Aeson.toJSON r, idJson e]) | ReadMark g r e <- entries]))
  -- Unknown messages are encoded as null.
  UnknownMessage _ -> Null

-- | Serialise session replies as JSON with canonicalised order where order does
-- not matter (preserving requested order for 'Events').
repliesJson :: [SessionMessage] -> Value
repliesJson = sorted . map reply
  where
    sortedIds = sorted . map idJson
    reply = \case
      Summary graphs -> tagged "summary" (sorted [Array (Vector.fromList [graphJson g, hex d]) | (g, HeadsDigest d) <- graphs])
      Heads g hs -> tagged "heads" (obj [("graph", graphJson g), ("heads", sortedIds hs)])
      Want wanted -> tagged "want" (sortedIds wanted)
      History g before limit -> tagged "history" (obj [("graph", graphJson g), ("before", sortedIds before), ("limit", Aeson.toJSON limit)])
      Read entries -> tagged "read" (sorted [Array (Vector.fromList [graphJson g, Aeson.toJSON r, idJson e]) | ReadMark g r e <- entries])
      m -> messageJson m

factsJson :: Facts -> Value
factsJson = sorted . map factJson . allFacts

stateJson :: AccountState -> Value
stateJson s = obj
  [ ("facts", factsJson (accountFacts s))
  , ("friends", sorted [ obj [("pk", pkJson k), ("wanted", Bool (friendWanted f)), ("request", maybe Null String (friendRequest f))]
                       | (k, f) <- Map.toList (accountFriends s), friendWanted f || isJust (friendRequest f) ])
  , ("merges", sorted [ obj [("chat", chatJson c), ("bot", pkJson (mergeBot m)), ("into", chatJson (mergeInto m)), ("into_bot", pkJson (mergeIntoBot m))]
                      | (c, m) <- Map.toList (accountMerges s) ])
  , ("relay_bots", sorted [obj [("chat", chatJson c), ("bot", pkJson b)] | (c, b) <- Map.toList (accountRelayBots s)])
  , ("read", sorted [obj [("graph", graphJson g), ("rank", Aeson.toJSON r), ("event", idJson i)] | (g, (r, i)) <- Map.toList (accountRead s)])
  , ("settings", sorted [ obj [ ("scope", scopeJson sc), ("kind", Aeson.toJSON k), ("setting", settingJson (keptValue v))
                              , ("bytes", maybe Null hex (keptBytes v)) ]
                        | (sc, kinds) <- Map.toList (accountSettings s), (k, v) <- Map.toList kinds ])
  , ("invites", sorted [ obj [ ("invite", idJson i), ("from", pkJson (inviteFrom v)), ("kind", chatKindJson (inviteKind v))
                             , ("name", String (inviteName v)), ("status", statusName (inviteStatus v))
                             , ("chat", maybe Null chatJson (inviteChat v))
                             , ("needs_password", Bool (inviteStatus v == Failed True)) ]
                       | (i, v) <- Map.toList (accountInvites s) ])
  , ("devices", sorted [obj [("pk", pkJson k), ("name", String n)] | (k, n) <- Map.toList (accountDevices s)])
  , ("push_endpoints", sorted [ obj [("device", pkJson k), ("url", String (endpointUrl e)), ("key", hex (endpointKey e)), ("auth", hex (endpointAuth e)), ("preview", Bool (endpointPreview e))]
                              | (k, e) <- Map.toList (accountEndpoints s) ])
  , ("device_infos", sorted [ obj [("device", pkJson k), ("app", String (descriptionApp d)), ("host", String (descriptionHost d)), ("os", String (descriptionOs d)), ("accounts", heldJson (descriptionAccounts d))]
                            | (k, d) <- Map.toList (accountDescriptions s) ])
  , ("chats_joined", sorted [obj [("intent", idJson i), ("chat", maybe Null chatJson c)] | (i, c) <- Map.toList (accountChats s)])
  ]
  where
    statusName = \case
      Pending  -> "pending"
      Joining  -> "joining"
      JoinedChat _ -> "joined"
      Failed _ -> "failed"
      Declined -> "declined"

countsJson :: EventStore -> Value
countsJson s = sorted [obj [("graph", graphJson g), ("count", Aeson.toJSON (countIn g s))] | g <- storeGraphs s]

-- Labels

data Labels = Labels (Map.Map Text Value) (Map.Map Text Text)

noLabels :: Labels
noLabels = Labels Map.empty Map.empty

addLabel :: Text -> Value -> Labels -> Labels
addLabel label val (Labels vs ns) =
  Labels (Map.insert label val vs) (Map.insertWith (\_ old -> old) (canonical val) label ns)

labelsOf :: Value -> Labels
labelsOf file = foldl addGraph withChats (sortedTable "graphs")
  where
    sortedTable k = case file ! k of
      Object o -> sortedFields o
      _        -> []
    add sigil ls (k, v) = addLabel (sigil <> k) (resolve ls v) ls
    withKeys = foldl (add "%") noLabels (sortedTable "keys")
    withChats = foldl (add "&") withKeys (sortedTable "chats")
    addGraph ls (k, v) = addLabel ("$" <> k) (graphJson g) ls
      where
        g = case variant (resolve ls v) of
          ("account", a) -> accountGraph (pk a)
          ("friend", ks) | [a, b] <- items ks -> friendGraph (pk a) (pk b)
          ("group", i) -> chatGraph (GroupChat (bytes i))
          ("conference", i) -> chatGraph (ConferenceChat (bytes i))
          other -> error ("Not a graph: " <> show other)

addEvent :: Text -> BS.ByteString -> Labels -> Labels
addEvent label bs =
  addLabel ("#" <> label) (hex bs) . addLabel ("@" <> label) (idJson (eventIdOf bs))

resolve :: Labels -> Value -> Value
resolve labels@(Labels vs _) = \case
  String s
    | Just v <- Map.lookup s vs -> v
    | Just (c, _) <- Text.uncons s, c `elem` ("%&$@#" :: String) -> error ("No label " <> Text.unpack s)
  Array a -> Array (fmap (resolve labels) a)
  Object o -> Object (fmap (resolve labels) o)
  v -> v

unresolve :: Labels -> Value -> Value
unresolve labels@(Labels _ ns) j
  | not (isScalar j), Just lbl <- Map.lookup (canonical j) ns = String lbl
  | Array a <- j = Array (fmap (unresolve labels) a)
  | Object o <- j = Object (fmap (unresolve labels) o)
  | otherwise = j
  where
    isScalar (Bool _)   = True
    isScalar (Number _) = True
    isScalar Null       = True
    isScalar _          = False

-- | Named events and event chains defined in a conformance test case.
data Pool = Pool
  { poolEvents :: [(Text, BS.ByteString)]
  , poolChains :: Map.Map Text [Text]
  }

poolBytes :: Pool -> Text -> [BS.ByteString]
poolBytes p label = case Map.lookup label (poolChains p) of
  Just members -> concatMap (poolBytes p) members
  Nothing -> maybe (error ("No event " <> Text.unpack label)) pure (lookup label (poolEvents p))

poolStore :: Pool -> Value -> EventStore
poolStore p labels = foldl insert' emptyStore (concatMap (poolBytes p . text) (items labels))

insert' :: EventStore -> BS.ByteString -> EventStore
insert' s bs = either (const s) snd (insert bs s)

-- | Verify (or bless) the encoded bytes for each event and register its labels.
pool :: Run -> Labels -> Value -> Value -> IO (Pool, Labels, Value)
pool r labels0 defaults testCase = do
  (p, labels, entries') <- go (items (testCase ! "events")) (Pool [] Map.empty) labels0 Map.empty []
  pure (p, labels, if testCase ! "events" == Null then testCase else setField "events" (Array (Vector.fromList (reverse entries'))) testCase)
  where
    go [] p labels _ acc = pure (p { poolEvents = reverse (poolEvents p) }, labels, acc)
    go (entry : rest) p labels ranks acc
      | Null /= entry ! "raw" = do
          let label = text (entry ! "label")
              bs = bytes (entry ! "raw")
          go rest p { poolEvents = (label, bs) : poolEvents p } (addEvent label bs labels) ranks (entry : acc)
      | String name <- entry ! "chain" = do
          let resolved = resolve labels merged
              after = case entry ! "after" of
                String a | first : _ <- poolBytes p { poolEvents = reverse (poolEvents p) } a -> Just (eventIdOf first)
                _ -> Nothing
              given = resolved ! "content"
              chain (parent, chAcc, ls, rs) i =
                let e = Event (graph (resolved ! "graph")) (pk (resolved ! "author")) (maybe [] pure parent)
                              (maybe 0 (\x -> rs Map.! x + 1) parent) (at i)
                              (if given == Null then Notice (Text.pack (show i)) else contentOf given)
                    bs = encodeEvent e
                    label = name <> Text.pack (show i)
                in (Just (eventIdOf bs), chAcc ++ [(label, bs)], addEvent label bs ls, Map.insert (eventIdOf bs) (eventRank e) rs)
              (_, members, labels', ranks') = foldl chain (after, [], labels, ranks) [0 .. (int (entry ! "count") :: Int) - 1]
          go rest p { poolEvents = reverse members ++ poolEvents p, poolChains = Map.insert name (map fst members) (poolChains p) }
             labels' ranks' (entry : acc)
      | otherwise = do
          let resolved = resolve labels merged
              parents = ids (resolved ! "parents")
              rank = case resolved ! "rank" of
                Null -> maybe 0 (+ 1) (maximumMay (mapMaybe (`Map.lookup` ranks) parents))
                r'   -> int r'
              e = Event (graph (resolved ! "graph")) (pk (resolved ! "author")) parents rank
                        (at (int (resolved ! "time") :: Int64)) (contentOf (resolved ! "content"))
              bs = encodeEvent e
              label = text (entry ! "label")
          entry' <- expect r labels "bytes" entry (hex bs)
          go rest p { poolEvents = (label, bs) : poolEvents p } (addEvent label bs labels) (Map.insert (eventIdOf bs) rank ranks) (entry' : acc)
      where
        merged = case (defaults, entry) of
          (Object d, Object e) -> Object (KeyMap.union e d)
          _                    -> entry
    maximumMay [] = Nothing
    maximumMay xs = Just (maximum xs)

named' :: Value -> Text
named' c = text (c ! "name")

-- | Apply several named section runners in order.
sections :: [(Text, Value -> IO (Value, [(Text, [String])]))] -> Value -> IO (Value, [(Text, [String])])
sections = go []
  where
    go acc [] file = pure (file, concat (reverse acc))
    go acc ((k, f) : rest) file = do
      (file', res) <- mapField k f file
      go (res : acc) rest file'

-- The files

codec :: Run -> Value -> IO (Value, [(Text, [String])])
codec r = sections
  [ ("ids", one $ \r' c -> expect r' noLabels "id" c (hex (idOf (variant (c ! "of")))))
  , ("events", one $ \r' c -> do
      let encoded = encodeEvent (eventOf (c ! "event"))
      c1 <- expect r' noLabels "bytes" c (hex encoded)
      c2 <- expect r' noLabels "id" c1 (idJson (eventIdOf encoded))
      check r' "decoded" (c2 ! "event") (decoded (eventJson <$> decodeEvent (bytes (c2 ! "bytes"))))
      pure c2)
  , ("event_decodings", one $ \r' c ->
      expect r' noLabels "event" c (decoded (eventJson <$> decodeEvent (bytes (c ! "bytes")))))
  , ("messages", one $ \r' c -> do
      c1 <- expect r' noLabels "bytes" c (hex (encodeMessage (messageOf (c ! "message"))))
      check r' "decoded" (c1 ! "message") (decodedMessage (c1 ! "bytes"))
      pure c1)
  , ("message_decodings", one $ \r' c ->
      expect r' noLabels "message" c (decodedMessage (c ! "bytes")))
  , ("packets", one $ \r' c ->
      expect r' noLabels "packets" c (Array (Vector.fromList (map hex (frames (bytes (c ! "message")))))))
  , ("reassembly", one $ \r' c ->
      expect r' noLabels "results" c (Array (Vector.fromList (reassembled (map bytes (items (c ! "packets")))))))
  , ("setting_edits", one $ \r' c -> do
      let old = either error id (decodeKept (bytes (c ! "setting")))
      expect r' noLabels "bytes" c (maybe Null hex (keptBytes (withSetting (settingOf (c ! "value")) old))))
  , ("pairing", one $ \r' c -> do
      let link = parseLink (text (c ! "link"))
      c1 <- expect r' noLabels "address" c (maybe Null (String . Text.toLower . linkAddress) link)
      c2 <- expect r' noLabels "code" c1 (maybe Null (String . linkCode) link)
      expect r' noLabels "request" c2 (maybe Null (String . requestMessage) link))
  ]
  where
    one f c = do
      (c', res) <- runCase r (named' c) (`f` c)
      pure (c', [res])
    idOf = \case
      ("account", k) -> let GraphId g = accountGraph (pk k) in g
      ("friend", ks) | [a, b] <- items ks -> let GraphId g = friendGraph (pk a) (pk b) in g
      ("group", i) -> let GraphId g = chatGraph (GroupChat (bytes i)) in g
      ("conference", i) -> let GraphId g = chatGraph (ConferenceChat (bytes i)) in g
      ("blob", d) -> let BlobId b = blobIdOf (bytes d) in b
      ("heads", hs) -> let HeadsDigest d = headsDigest (ids hs) in d
      other -> error ("Not an ID: " <> show other)
    decodedMessage v = decoded (maybe Null messageJson <$> decodeMessage (bytes v))
    reassembled = go reassembler
      where
        go _ [] = []
        go r' (p : ps) = case push p r' of
          Left (_, r'')  -> "error" : go r'' ps
          Right (m, r'') -> maybe Null hex m : go r'' ps
    -- Decode a setting through the event codec.
    decodeKept bs = case decodeEvent (encodeEvent (Event (GraphId (BS.replicate 32 0)) (PublicKey (BS.replicate 32 0)) [] 0 (at (0 :: Int))
                                                     (SettingContent AccountScope (Kept (UnknownSetting (Unrecognised 0 Nothing)) (Just bs))))) of
      Right (Event _ _ _ _ _ (SettingContent _ s)) -> Right s
      Right _                                      -> Left "Not a setting"
      Left e                                       -> Left e

state :: Run -> Value -> IO (Value, [(Text, [String])])
state r file = sections
  [ ("account_states", accountState)
  , ("live_facts", liveFact)
  ] file
  where
    base = labelsOf file
    defaults = file ! "defaults"
    account = graph (resolve base (defaults ! "graph"))
    accountState c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        (p, labels, c1) <- pool r' base defaults c
        let fold' events = stateJson (accountOf account (foldl insert' emptyStore events))
            now = fold' (map snd (poolEvents p))
        check r' "state, from the events reversed" now (fold' (reverse (map snd (poolEvents p))))
        expect r' labels "state" c1 now
      pure (c', [res])
    liveFact c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        let before = foldl (\fs (s, v) -> setFact s v fs) noFacts (map factOf (items (resolve base (c ! "before"))))
            after = updateFacts (map factOf (items (resolve base (c ! "update")))) before
        expect r' base "after" c (factsJson after)
      pure (c', [res])

store' :: Run -> Value -> IO (Value, [(Text, [String])])
store' r file = mapField "stores" one file
  where
    base = labelsOf file
    defaults = file ! "defaults"
    one c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        (p, labels, c1) <- pool r' base defaults c
        let inserted = concatMap (poolBytes p . text) (items (c1 ! "inserts"))
            step (keptStore, done) bs = case insert bs keptStore of
              Right (_, keptStore') -> (keptStore', done ++ [Bool True])
              Left _                -> (keptStore, done ++ [Bool False])
            (s, results) = foldl step (emptyStore, []) inserted
            graphsVal = sorted
              [ obj [ ("graph", graphJson g), ("heads", sorted (map idJson (headsOf g s)))
                    , ("frontier", sorted (map (idJson . fst) (frontier g s))), ("count", Aeson.toJSON (countIn g s)) ]
              | g <- storeGraphs s ]
        c2 <- expect r' noLabels "results" c1 (Array (Vector.fromList results))
        c3 <- expect r' labels "graphs" c2 graphsVal
        case c3 ! "display" of
          Array gs -> expect r' labels "display_order" c3 $ Array $ Vector.fromList
            [idsJson (map fst (displayOrder (graph g) s)) | g <- items (resolve labels (Array gs))]
          _ -> pure c3
      pure (c', [res])

-- | Return the single action key in a step object (ignoring result keys).
actionOf :: [Text] -> Value -> (Text, Value)
actionOf others step = case [(Key.toText k, v) | Object o <- [step], (k, v) <- KeyMap.toList o, Key.toText k `notElem` others] of
  [one] -> one
  other -> error ("Not a step: " <> show other)

-- | Drive a home store and a replica until both sides have no further replies.
-- This returns 'Nothing' if the session exceeds 'maxRounds'.
converse :: EventStore -> Replica -> [SessionMessage] -> Maybe (EventStore, Replica)
converse = go maxRounds
  where
    go 0 _ _ _ = Nothing
    go _ home replica [] = Just (home, replica)
    go n home replica toReplica =
      let step (h, r, next) message =
            let (replies, r') = received message r
                (h', more) = foldl reply (h, []) replies
            in (h', r', next ++ more)
          reply (h, more) = \case
            Events es -> (foldl insert' h es, more)
            m         -> (h, more ++ answer h m)
          (home', replica', next') = foldl step (home, replica, []) toReplica
      in go (n - 1) home' replica' next'

session :: Run -> Value -> IO (Value, [(Text, [String])])
session r file = sections
  [ ("answers", answerCase)
  , ("replicas", replicaCase)
  ] file
  where
    base = labelsOf file
    defaults = file ! "defaults"
    results = ["replies", "event", "push", "replica", "home", "caught_up", "read"] :: [Text]
    readMarksJson rep = sorted [Array (Vector.fromList [graphJson g, Aeson.toJSON rank, idJson eid]) | (g, (rank, eid)) <- Map.toList (replicaRead rep)]
    answerCase c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        (p, labels, c1) <- pool r' base defaults c
        let s = poolStore p (c1 ! "store")
            message = if c1 ! "message" == "summary" then summary s else messageOf (resolve labels (c1 ! "message"))
        expect r' labels "replies" c1 (repliesJson (answer s message))
      pure (c', [res])
    replicaCase c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        (p, labels0, c1) <- pool r' base defaults c
        let start = (poolStore p (c1 ! "home_store"), newReplica (pk (resolve labels0 (c1 ! "device"))) (pk (resolve labels0 (c1 ! "home"))) emptyStore, labels0)
        (_, steps') <- runSteps r' p start (zip [1 :: Int ..] (items (c1 ! "steps")))
        pure (setField "steps" (Array (Vector.fromList steps')) c1)
      pure (c', [res])
    runSteps _ _ st [] = pure (st, [])
    runSteps r' p st (x : xs) = do
      (st', step') <- runStep r' p st x
      (st'', rest) <- runSteps r' p st' xs
      pure (st'', step' : rest)
    runStep r' p (home, replica, labels) (i, step) = do
      let (action, spec') = actionOf results step
          what = "step " <> show i <> ", " <> Text.unpack action
      case action of
        "receive" -> do
          let (replies, replica') = received (messageOf (resolve labels spec')) replica
          step1 <- expect r' labels "replies" step (repliesJson replies)
          step2 <- expect r' noLabels "caught_up" step1 (Bool (caughtUp replica'))
          step3 <- if step2 ! "read" /= Null then expect r' labels "read" step2 (readMarksJson replica') else pure step2
          pure ((home, replica', labels), step3)
        "mark_read" -> do
          let a = items (resolve labels spec')
              (pushed, replica') = markRead (graph (a !! 0)) (int (a !! 1)) (eventId (a !! 2)) replica
          step1 <- expect r' labels "push" step (repliesJson pushed)
          step2 <- expect r' labels "read" step1 (readMarksJson replica')
          pure ((home, replica', labels), step2)
        "offline" -> pure ((home, offline replica, labels), step)
        "home_add" -> pure ((foldl insert' home (concatMap (poolBytes p . text) (items spec')), replica, labels), step)
        "author" -> do
          let a = resolve labels spec'
              (_, bs, pushed, replica') = author (graph (a ! "graph")) (at (int (a ! "time") :: Int64)) (contentOf (a ! "content")) replica
              labels' = addEvent (text (a ! "label")) bs labels
              home' = foldl insert' home (concat [es | Events es <- pushed])
          step1 <- expect r' labels' "event" step (either (const "error") eventJson (decodeEvent bs))
          step2 <- expect r' labels' "push" step1 (repliesJson pushed)
          pure ((home', replica', labels'), step2)
        "converse" -> do
          let start' = if spec' == "session" then [hello, summary home] else map messageOf (items (resolve labels spec'))
          case converse home replica start' of
            Nothing -> check r' (what <> ": the session never ends") Null (Bool True) >> pure ((home, replica, labels), step)
            Just (home', replica') -> do
              step1 <- expect r' labels "replica" step (countsJson (fromMaybe emptyStore (replicaKept replica')))
              step2 <- expect r' labels "home" step1 (countsJson home')
              step3 <- expect r' noLabels "caught_up" step2 (Bool (caughtUp replica'))
              pure ((home', replica', labels), step3)
        _ -> error ("Not a step: " <> Text.unpack action)

-- | Check or bless event bytes for client-level conformance files.
poolOnly :: Text -> Run -> Value -> IO (Value, [(Text, [String])])
poolOnly section r file = mapField section one file
  where
    base = labelsOf file
    defaults = file ! "defaults"
    one c = do
      (c', res) <- runCase r (named' c) $ \r' -> do
        (_, _, c1) <- pool r' base defaults c
        pure c1
      pure (c', [res])

viewCases, homeCases, deviceCases :: Run -> Value -> IO (Value, [(Text, [String])])
viewCases = poolOnly "views"
homeCases = poolOnly "homes"
deviceCases = poolOnly "devices"

-- Randomized view conformance cases (deterministic xorshift64 generator + modelView).

viewRandom :: Run -> Value -> IO (Value, [(Text, [String])])
viewRandom r file = do
  let generated = randomViews 1 100
  if runBless r
    then pure (generated, [("cases", [])])
    else do
      (_, res) <- runCase r "cases" $ \r' -> check r' "cases" file generated
      pure (file, [res])

nextRng :: Word64 -> Word64
nextRng s0 =
  let s1 = s0 `xor` shiftL s0 13
      s2 = s1 `xor` shiftR s1 7
  in s2 `xor` shiftL s2 17

belowRng :: Word64 -> Word64 -> (Word64, Word64)
belowRng n s = let s' = nextRng s in (s' `mod` n, s')

chanceRng :: Word64 -> (Bool, Word64)
chanceRng s = let (v, s') = belowRng 2 s in (v == 0, s')

randomViews :: Word64 -> Int -> Value
randomViews seed count = obj [("keys", obj [("me", pkJson me)]), ("views", Array (Vector.fromList views))]
  where
    me = PublicKey (BS.replicate 32 1)
    bob = PublicKey (BS.replicate 32 2)
    carol = PublicKey (BS.replicate 32 3)
    club = BS.replicate 32 9
    views = go 0 seed
    go n _ | n >= count = []
    go n s0 =
      let (isGroup, s1) = chanceRng s0
          g = if isGroup then chatGraph (GroupChat club) else friendGraph me bob
          (items', s2) = belowRng 5 s1
          totalItems = 1 + items'
          (stFinal, bsRev, storyRev, heldRev, s3) =
            buildCase isGroup g totalItems (0 :: Word64) (0 :: Word64) emptyStore [] [] [] [] s2
          chatVal = if isGroup then tagged "group" (hex club) else tagged "friend" (pkJson bob)
          caseVal = obj
            [ ("name", String ("random " <> Text.pack (show n)))
            , ("story", Array (Vector.fromList (map String (reverse storyRev))))
            , ("chat", chatVal)
            , ("held", Array (Vector.fromList (reverse heldRev)))
            , ("events", Array (Vector.fromList [obj [("bytes", hex b)] | b <- reverse bsRev]))
            , ("view", modelView stFinal g me isGroup)
            ]
      in caseVal : go (n + 1) s3

    buildCase isGroup g totalItems written time' store bs story heldAcc fates s
      | written >= totalItems && null fates = (store, bs, story, heldAcc, s)
      | otherwise =
          let time'' = time' + 1
              (pickFate, s1) = if written == totalItems
                then (True, s)
                else if not (null fates) then chanceRng s else (False, s)
          in if pickFate
               then
                 let (idx64, s2) = belowRng (fromIntegral (length fates)) s1
                     idx = fromIntegral idx64
                     (before, (nm, evs), after) = case splitAt idx fates of
                       (b', x : a') -> (b', x, a')
                       _            -> error "empty fates"
                     (nxt, restEvs) = case evs of
                       e : es -> (e, es)
                       []     -> error "empty fate"
                     fates' = before <> (if null restEvs then [] else [(nm, restEvs)]) <> after
                     (_, b, stNext) = create g me (at time'') nxt store
                     story' = ("home: " <> describeContent nxt <> " " <> nm) : story
                 in buildCase isGroup g totalItems written time'' stNext (b : bs) story' heldAcc fates' s2
               else
                 let nm = "m" <> Text.pack (show written)
                     written' = written + 1
                     (kind, s2) = belowRng 3 s1
                     (author', content', isFile, heldAcc', s3) = case kind of
                       0 -> (me, Send "Me" (Text.encodeUtf8 nm) Normal, False, heldAcc, s2)
                       1 ->
                         let blobId = BlobId (BS.replicate 32 (0x10 + fromIntegral written' :: Word8))
                             (keepHeld, s2') = chanceRng s2
                             heldAcc'' = if keepHeld then blobJson (Just blobId) : heldAcc else heldAcc
                         in (me, File "Me" Nothing (nm <> ".png") 3 False (Since (Just blobId)), True, heldAcc'', s2')
                       _ ->
                         let (who, fromPk, whoName) = if isGroup then (carol, Just carol, "Carol") else (bob, Nothing, "Bob")
                         in (who, Received fromPk whoName (Text.encodeUtf8 nm) Normal, False, heldAcc, s2)
                     story' = ((if author' == me then "me" else "them") <> ": " <> (if isFile then "file " else "") <> nm) : story
                     (eid, b, stNext) = create g author' (at time'') content' store
                     (fates', s4) = if author' == me
                       then let (fs, s3') = fateRng s3 eid nm isFile isGroup
                            in (if null fs then fates else fates <> [(nm, fs)], s3')
                       else (fates, s3)
                 in buildCase isGroup g totalItems written' time'' stNext (b : bs) story' heldAcc' fates' s4

    fateRng s eid nm isFile isGroup =
      let (choice, s') = belowRng 4 s
          evs = case (isFile, choice) of
            (_, 0)          -> []
            (_, 1)          -> [Refused eid ("No " <> nm)]
            (True, ok)      -> [FileEnded eid (ok == 2) (Since Nothing)]
            (False, 2)      -> [Sent eid]
            (False, _)
              | isGroup     -> [Sent eid]
              | otherwise   -> [Sent eid, Delivered eid]
      in (evs, s')

    describeContent = \case
      Refused _ reason -> "refused (" <> reason <> ")"
      FileEnded _ True _ -> "sent all of"
      FileEnded _ False _ -> "failed to send"
      Sent _ -> "sent"
      Delivered _ -> "had a receipt for"
      _ -> error "homes write no other fates"

modelView :: EventStore -> GraphId -> PublicKey -> Bool -> Value
modelView store g me isGroup = Array (Vector.fromList (mapMaybe entryOf events))
  where
    events = displayOrder g store
    entryOf (eid, ev) = do
      (kind, txt) <- case eventContent ev of
        Send _ msg _       -> Just ("text" :: Text, Text.decodeUtf8 msg)
        Received _ _ msg _ -> Just ("text", Text.decodeUtf8 msg)
        File _ _ nm _ _ _  -> Just ("file", nm)
        _                  -> Nothing
      let about = [c | (_, e') <- events, let c = eventContent e', aboutEvent eid c]
          baseFields = [("kind", String kind), ("text", String txt), ("mine", Bool (eventAuthor ev == me))]
          extraFields
            | eventAuthor ev /= me = [("state", String "received")]
            | otherwise = case about of
                [Refused _ reason]          -> [("state", String "failed"), ("reason", String reason)]
                [FileEnded _ False _]       -> [("state", String "failed")]
                [FileEnded _ True _]
                  | not isGroup             -> [("state", String "delivered")]
                  | otherwise               -> [("state", String "sent")]
                [Sent _]                    -> [("state", String "sent")]
                [Sent _, Delivered _]       -> [("state", String "delivered")]
                []                          -> [("state", String "pending")]
                other                       -> error ("homes write no such fates: " <> show other)
      pure (obj (baseFields <> extraFields))
    aboutEvent eid = \case
      Sent i          -> i == eid
      Delivered i     -> i == eid
      Refused i _     -> i == eid
      FileEnded i _ _ -> i == eid
      _               -> False

