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

-- | Unknown kinds are normal messages.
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

-- | Conversation kinds (in a conversation's graph) have tags from 0, and
-- account kinds from 64. Messages are bytes as Tox carries them. Only clients
-- that show them decode them.
data Content
  = Received (Maybe PublicKey) Text BS.ByteString MessageKind
    -- ^ A message in a group or conference: the sender, the sender's name at
    -- the time, and the message.
  | Send Text BS.ByteString MessageKind
    -- ^ A device asks the home to send this, with our name at the time.
  | Sent EventId
    -- ^ Tox took the 'Send'.
  | Delivered EventId
  | Notice Text
  | File Text (Maybe Bytes32) Text Word64 Bool (Since 3 (Maybe BlobId))
    -- ^ Sender's name, Tox file ID, file name, size, whether it's incoming,
    -- and (from a device) the blob it asks the home to send.
  | FileEnded EventId Bool (Since 3 (Maybe BlobId))
    -- ^ Whether it went OK, and the blob of the file at the home.
  | FileAnswered EventId Bool
    -- ^ A device accepts or declines a file.
  | CallStarted Text Bool Bool
    -- ^ Sender's name, incoming, video.
  | CallEnded EventId (Maybe Word64) (Since 3 Bool)
    -- ^ Connected time in ms, if it connected, and whether it rang here and
    -- was declined.
  | ReceivedPrivately PublicKey Text BS.ByteString MessageKind
    -- ^ A private message in a group: the sender, the sender's name at the
    -- time, and the message.
  | SendPrivately PublicKey Text BS.ByteString MessageKind
    -- ^ A device asks the home to send this privately, with our name at the
    -- time.
  | PeerJoined PublicKey Text
    -- ^ Who joined the chat, and as what name.
  | PeerLeft PublicKey Text
    -- ^ The peer who left, and the name they had when leaving.
  | PeerRenamed PublicKey Text Text
    -- ^ Their old name and new one.
  | TopicSet (Maybe PublicKey) Text Text
    -- ^ Who set a group's topic (by key where the home knows it, and name),
    -- and the topic.
  | TitleSet (Maybe PublicKey) Text Text
    -- ^ The same for the chat's name: a conference title or a group name.
  | Moderated (Maybe PublicKey) Text (Maybe PublicKey) Text (Maybe Role)
    -- ^ Who gave whom (each as in 'TopicSet') a role, or kicked them where
    -- there's none.
  | Refused EventId Text
    -- ^ An event from a device that the home took but can't carry out. The
    -- text says why.
  | WantFriend PublicKey (Maybe Text) (Since 3 (Maybe Word32))
    -- ^ With the friend request message and nospam.
  | UnwantFriend PublicKey
  | ReadUpTo GraphId EventId Word64
    -- ^ With the event's rank.
  | FriendRequest PublicKey Text
  | MergeChat ChatId PublicKey ChatId PublicKey Bool
  | RelayBot ChatId PublicKey Bool
  | FactContent Subject Value
  | Wish Subject Value
  | ChatInvite PublicKey ChatKind Text BS.ByteString
    -- ^ Friend, chat kind, name (empty for conferences), and the data Tox
    -- joins it with.
  | AnswerInvite EventId Bool (Since 3 (Maybe Text))
    -- ^ Join or decline, with the group's password.
  | InviteJoined EventId (Maybe ChatId) (Since 3 Bool)
    -- ^ The chat joined, or 'Nothing' if Tox refused, and whether it was a
    -- missing or wrong password.
  | SettingContent Scope (Kept Setting)
  | ClearSetting Scope Word32
  | Device PublicKey Text
    -- ^ With its name.
  | DeviceGone PublicKey
  | NewChat ChatKind Text Privacy
    -- ^ Asks the home to found a group (with its privacy) or a conference.
  | JoinChat Bytes32 (Maybe Text)
    -- ^ Asks the home to join a public group by chat ID and password.
  | InviteToChat ChatId PublicKey
  | ChatJoined EventId (Maybe ChatId)
    -- ^ Result of a 'NewChat' or 'JoinChat': the chat, or 'Nothing' if Tox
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
    -- ^ Content from a newer version, or with a value we don't know. We store
    -- such content and pass it on, but don't understand it.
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

-- | Get the event a mark is about. Marks say that a message was sent or
-- delivered, or that a file or call ended.
refersTo :: Content -> Maybe EventId
refersTo = \case
  Sent i           -> Just i
  Delivered i      -> Just i
  FileEnded i _ _  -> Just i
  FileAnswered i _ -> Just i
  CallEnded i _ _  -> Just i
  Refused i _      -> Just i
  _                -> Nothing

-- | Written as @[version, event]@. The hash of this encoding is the event ID.
data Event = Event
  { eventGraph   :: GraphId
  , eventAuthor  :: PublicKey
  , eventParents :: [EventId]
  , eventRank    :: Word64
  , eventTime    :: Time
    -- ^ Milliseconds since the Unix epoch, on the author's clock.
  , eventContent :: Content
  } deriving (Eq, Show, Generic)

-- | Event fields without the version.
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

-- | Decode an event. Nothing may follow, because the ID is the hash of these
-- bytes.
decodeEvent :: BS.ByteString -> Either String Event
decodeEvent = first show . decode
