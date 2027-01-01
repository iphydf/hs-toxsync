{-# LANGUAGE DataKinds     #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
-- | Immutable, content-addressed records. All account state is derived from
-- them.
module Tox.Sync.Event
  ( Event (..)
  , Content (..)
  , MessageKind (..)
  , ChatKind (..)
  , HeldAccount (..)
  , Since (..)
  , Unrecognised (..)
  , eventVersion
  , contentTag
  , refersTo
  , encodeEvent
  , decodeEvent
  ) where

import           Data.Bifunctor    (first)
import qualified Data.ByteString   as BS
import           Data.Schema.Codec (Codec, HasCodec (..), Lenience (..),
                                    Since (..), SumOptions (..),
                                    Unrecognised (..), decode,
                                    defaultSumOptions, encode, genericCodecWith,
                                    invmap, refine)
import           Data.Text         (Text)
import           Data.Word         (Word32, Word64, Word8)
import           GHC.Generics      (Generic)

import           Tox.Sync.Fact
import           Tox.Sync.Id
import           Tox.Sync.Setting

eventVersion :: Word64
eventVersion = 3

data MessageKind = Normal | Action
  deriving (Eq, Show)

-- | Unknown message kinds just fall back to normal messages.
instance HasCodec MessageKind where
  codec = invmap (\k -> if k == 1 then Action else Normal) fromKind (codec :: Codec Word8)
    where
      fromKind Normal = 0
      fromKind Action = 1

data ChatKind = GroupKind | ConferenceKind
  deriving (Eq, Show, Generic)

instance HasCodec ChatKind

-- | An account present on a client.
data HeldAccount = HeldAccount
  { heldAccount :: PublicKey
    -- ^ Public key of the home device for this account.
  , heldName    :: Text
  , heldHome    :: Bool
    -- ^ Whether this client is the home device for the account.
  } deriving (Eq, Show, Generic)

instance HasCodec HeldAccount

-- | Event payloads. Conversation events (in conversation graphs) use tags
-- starting at 0, and account events use tags starting at 64. Message payloads
-- are stored as raw Tox bytes so only displaying clients need to decode them.
data Content
  = Received (Maybe PublicKey) Text BS.ByteString MessageKind
    -- ^ Incoming message in a conversation: sender key (if known), sender name
    -- at the time, message bytes, and kind.
  | Send Text BS.ByteString MessageKind
    -- ^ Request from a device for the home to send a message (includes our
    -- display name at the time).
  | Sent EventId
    -- ^ Tox accepted the corresponding 'Send' event.
  | Delivered EventId
  | Notice Text
  | File Text (Maybe Bytes32) Text Word64 Bool (Since 3 (Maybe BlobId))
    -- ^ File transfer event: sender name, Tox file ID, file name, size,
    -- incoming flag, and (for device-initiated files) the blob ID to fetch and
    -- send.
  | FileEnded EventId Bool (Since 3 (Maybe BlobId))
    -- ^ Completion marker for a 'File' event: success flag and optional blob ID
    -- stored at the home.
  | FileAnswered EventId Bool
    -- ^ Accept or decline decision from a device for an incoming file.
  | CallStarted Text Bool Bool
    -- ^ Call start event: peer name, incoming flag, and video flag.
  | CallEnded EventId (Maybe Word64) (Since 3 Bool)
    -- ^ Call completion event: connected duration in ms (if answered) and
    -- whether a ringing call was declined locally.
  | ReceivedPrivately PublicKey Text BS.ByteString MessageKind
    -- ^ Incoming private message in a group: sender key, sender name at the
    -- time, message bytes, and kind.
  | SendPrivately PublicKey Text BS.ByteString MessageKind
    -- ^ Request from a device for the home to send a private group message
    -- (with sender display name at the time).
  | PeerJoined PublicKey Text
    -- ^ Peer public key and display name upon joining the chat.
  | PeerLeft PublicKey Text
    -- ^ Peer public key and display name at the time of departure.
  | PeerRenamed PublicKey Text Text
    -- ^ Peer public key, previous display name, and new display name.
  | TopicSet (Maybe PublicKey) Text Text
    -- ^ Group topic change: author key (if known to the home), author name, and
    -- new topic text.
  | TitleSet (Maybe PublicKey) Text Text
    -- ^ Chat rename (conference title or group name): author key (if known),
    -- author name, and new name.
  | Moderated (Maybe PublicKey) Text (Maybe PublicKey) Text (Maybe Role)
    -- ^ Moderation action: actor key/name, target key/name, and assigned role
    -- (or 'Nothing' if the target was kicked).
  | Refused EventId Text
    -- ^ Recorded by the home when a valid device event cannot be executed. The
    -- text explains the reason.
  | WantFriend PublicKey (Maybe Text) (Since 3 (Maybe Word32))
    -- ^ Request to add or accept a friend (optional request message and nospam).
  | UnwantFriend PublicKey
  | ReadUpTo GraphId EventId Word64
    -- ^ Read watermark for a conversation, including the event rank.
  | FriendRequest PublicKey Text
  | MergeChat ChatId PublicKey ChatId PublicKey Bool
  | RelayBot ChatId PublicKey Bool
  | FactContent Subject Value
  | Wish Subject Value
  | ChatInvite PublicKey ChatKind Text BS.ByteString
    -- ^ Incoming chat invite: inviting friend, chat kind, chat name (empty for
    -- conferences), and opaque Tox invite data.
  | AnswerInvite EventId Bool (Since 3 (Maybe Text))
    -- ^ Join or decline response to a 'ChatInvite' with an optional group
    -- password.
  | InviteJoined EventId (Maybe ChatId) (Since 3 Bool)
    -- ^ Outcome of joining an invite: resulting chat ID (or 'Nothing' if Tox
    -- refused) and whether the failure was a missing or wrong password.
  | SettingContent Scope (Kept Setting)
  | ClearSetting Scope Word32
  | Device PublicKey Text
    -- ^ Paired device public key and display name.
  | DeviceGone PublicKey
  | NewChat ChatKind Text Privacy
    -- ^ Request for the home to create a group (with the given privacy) or a
    -- conference.
  | JoinChat Bytes32 (Maybe Text)
    -- ^ Request for the home to join a public group by chat ID and optional
    -- password.
  | InviteToChat ChatId PublicKey
  | ChatJoined EventId (Maybe ChatId)
    -- ^ Result of a 'NewChat' or 'JoinChat' request, or 'Nothing' if Tox
    -- refused.
  | PushEndpoint PublicKey Text BS.ByteString BS.ByteString (Since 3 Bool)
    -- ^ Web Push endpoint used by the home to wake a device (device key, URL,
    -- P-256 public key, auth secret, and whether the home encrypts a preview
    -- instead of an empty message). An empty URL removes the endpoint.
  | DeviceInfo PublicKey Text Text Text [HeldAccount]
    -- ^ Self-description of a device (device key, client, host, operating
    -- system, and accounts on the client). The host is the phone device name
    -- or computer hostname.
  | UnknownContent Unrecognised
    -- ^ Event content from a newer protocol version or with an unknown value.
    -- We just keep and forward it unchanged.
  deriving (Eq, Show, Generic)

instance HasCodec Content where
  codec = genericCodecWith defaultSumOptions
    { sumTags = Just ([0 .. 18] <> [64 .. 84])
    , sumLenience = UnknownTags
    }

contentTag :: Content -> Word64
contentTag = \case
  Received {}       -> 0
  Send {}           -> 1
  Sent _            -> 2
  Delivered _       -> 3
  Notice _          -> 4
  File {}           -> 5
  FileEnded {}      -> 6
  FileAnswered {}   -> 7
  CallStarted {}    -> 8
  CallEnded {}      -> 9
  ReceivedPrivately {} -> 10
  SendPrivately {}  -> 11
  PeerJoined {}     -> 12
  PeerLeft {}       -> 13
  PeerRenamed {}    -> 14
  TopicSet {}       -> 15
  TitleSet {}       -> 16
  Moderated {}      -> 17
  Refused {}        -> 18
  WantFriend {}     -> 64
  UnwantFriend _    -> 65
  ReadUpTo {}       -> 66
  FriendRequest {}  -> 67
  MergeChat {}      -> 68
  RelayBot {}       -> 69
  FactContent {}    -> 70
  Wish {}           -> 71
  ChatInvite {}     -> 72
  AnswerInvite {}   -> 73
  InviteJoined {}   -> 74
  SettingContent {} -> 75
  ClearSetting {}   -> 76
  Device {}         -> 77
  DeviceGone _      -> 78
  NewChat {}        -> 79
  JoinChat {}       -> 80
  InviteToChat {}   -> 81
  ChatJoined {}     -> 82
  PushEndpoint {}   -> 83
  DeviceInfo {}     -> 84
  UnknownContent (Unrecognised t _) -> t

-- | Return the referenced event ID for status markers (such as 'Sent',
-- 'Delivered', 'FileEnded', 'CallEnded', or 'Refused').
refersTo :: Content -> Maybe EventId
refersTo = \case
  Sent i           -> Just i
  Delivered i      -> Just i
  FileEnded i _ _  -> Just i
  FileAnswered i _ -> Just i
  CallEnded i _ _  -> Just i
  Refused i _      -> Just i
  _                -> Nothing

-- | Serialised as @[version, event]@. The SHA-256 hash of the encoded bytes is
-- the event ID.
data Event = Event
  { eventGraph   :: GraphId
  , eventAuthor  :: PublicKey
  , eventParents :: [EventId]
  , eventRank    :: Word64
  , eventTime    :: Time
    -- ^ Event timestamp in milliseconds since the Unix epoch (author clock).
  , eventContent :: Content
  } deriving (Eq, Show, Generic)

-- | Event fields without the leading version number.
newtype Body = Body Event

instance HasCodec Body where
  codec = invmap Body (\(Body e) -> e) (genericCodecWith defaultSumOptions)

instance HasCodec Event where
  codec = refine "Unknown event version" known (\e -> (eventVersion, Body e)) codec
    where
      known (version, Body e)
        | version == eventVersion = Just e
        | otherwise = Nothing

encodeEvent :: Event -> BS.ByteString
encodeEvent = encode

-- | Decode an encoded event. This rejects trailing bytes because the event ID
-- comes from the exact encoded bytes.
decodeEvent :: BS.ByteString -> Either String Event
decodeEvent = first show . decode
