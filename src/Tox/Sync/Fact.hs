{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
-- | Tox state for the account, friends, chats, and chat peers, represented as
-- subject-value pairs. A wish is a desired fact requested by a device.
module Tox.Sync.Fact
  ( Subject (..)
  , Value (..)
  , UserStatus (..)
  , Connection (..)
  , Role (..)
  , Privacy (..)
  , VoiceState (..)
  , CallState (..)
  , valueKind
  , isKept
  , isWishable
    -- * Sets of facts
  , Facts
  , noFacts
  , factsOf
  , allFacts
  , setFact
  , updateFacts
  ) where

import qualified Data.ByteString   as BS
import           Data.Map.Strict   (Map)
import qualified Data.Map.Strict   as Map
import           Data.Schema.Codec (HasCodec (..), Lenience (..),
                                    SumOptions (..), Unrecognised (..),
                                    defaultSumOptions, genericCodecWith)
import           Data.Text         (Text)
import           Data.Word         (Word32, Word64)
import           GHC.Generics      (Generic)

import           Tox.Sync.Id

data Subject
  = AccountSubject
  | FriendSubject PublicKey
  | ChatSubject ChatId
  | PeerSubject ChatId PublicKey
    -- ^ A peer in a chat.
  deriving (Eq, Ord, Show, Generic)

instance HasCodec Subject

data UserStatus = Online | Away | Busy
  deriving (Eq, Show, Enum, Bounded, Generic)

instance HasCodec UserStatus

data Connection = NoConnection | Tcp | Udp
  deriving (Eq, Show, Enum, Bounded, Generic)

instance HasCodec Connection

data Role = Founder | Moderator | User | Observer
  deriving (Eq, Show, Enum, Bounded, Generic)

instance HasCodec Role

data Privacy = Public | Private
  deriving (Eq, Show, Enum, Bounded, Generic)

instance HasCodec Privacy

data VoiceState = VoiceEveryone | VoiceModerators | VoiceFounder
  deriving (Eq, Show, Enum, Bounded, Generic)

instance HasCodec VoiceState

-- | State of a call as observed by the home.
data CallState
  = NoCall
  | Ringing Bool
    -- ^ Incoming call ringing at the home ('True' for video).
  | Answered
    -- ^ Active call currently relayed through a device.
  deriving (Eq, Show, Generic)

instance HasCodec CallState

-- | A subject can hold at most one value per kind (identified by its wire tag).
data Value
  = Name Text
  | StatusMessage Text
  | Status UserStatus
  | ConnectionValue Connection
  | Typing Bool
  | Topic Text
  | RoleValue Role
  | PrivacyValue Privacy
  | PeerLimit Word32
  | Password Text
    -- ^ Empty string indicates no password.
  | TopicLock Bool
  | VoiceStateValue VoiceState
  | Joined Bool
  | SelfName Text
    -- ^ Our own display name in a chat (when the chat has a per-chat nick).
  | Present Bool
  | Address BS.ByteString
  | CallValue CallState
  | CallRelay Bool
    -- ^ True if the home supports relaying account calls to devices.
  | SelfKey PublicKey
    -- ^ Our own public key within a group (distinct per group).
  | Avatar (Maybe BlobId)
  | LastOnline Word64
    -- ^ Timestamp when an offline friend was last online (ms since Unix epoch).
  | UnknownValue Unrecognised
    -- ^ Value from a newer protocol version or an unknown Tox enum value.
  deriving (Eq, Show, Generic)

instance HasCodec Value where
  codec = genericCodecWith defaultSumOptions { sumLenience = UnknownTags }

valueKind :: Value -> Word64
valueKind = \case
  Name _            -> 0
  StatusMessage _   -> 1
  Status _          -> 2
  ConnectionValue _ -> 3
  Typing _          -> 4
  Topic _           -> 5
  RoleValue _       -> 6
  PrivacyValue _    -> 7
  PeerLimit _       -> 8
  Password _        -> 9
  TopicLock _       -> 10
  VoiceStateValue _ -> 11
  Joined _          -> 12
  SelfName _        -> 13
  Present _         -> 14
  Address _         -> 15
  CallValue _       -> 16
  CallRelay _       -> 17
  SelfKey _         -> 18
  Avatar _          -> 19
  LastOnline _      -> 20
  UnknownValue (Unrecognised kind _) -> kind

-- | Whether this fact is persisted in the account graph. Ephemeral facts (such
-- as connection status or typing) are only sent live in a session.
isKept :: Subject -> Value -> Bool
isKept s v = case (s, v) of
  (PeerSubject _ _, _)        -> False
  (_, ConnectionValue _)      -> False
  (_, Typing _)               -> False
  (_, Present _)              -> False
  (_, CallValue _)            -> False
  (_, CallRelay _)            -> False
  (_, LastOnline _)           -> False
  (FriendSubject _, Status _) -> False
  _                           -> True

-- | Whether a device can emit a 'Wish' for this fact (i.e. the home can apply
-- it to Tox).
isWishable :: Subject -> Value -> Bool
isWishable s v = case (s, v) of
  (AccountSubject, Name _)                       -> True
  (AccountSubject, StatusMessage _)              -> True
  (AccountSubject, Status _)                     -> True
  (AccountSubject, Avatar _)                     -> True
  (ChatSubject (ConferenceChat _), Name _)       -> True
  (ChatSubject (ConferenceChat _), Joined False) -> True
  (ChatSubject (GroupChat _), Topic _)           -> True
  (ChatSubject (GroupChat _), PrivacyValue _)    -> True
  (ChatSubject (GroupChat _), PeerLimit _)       -> True
  (ChatSubject (GroupChat _), Password _)        -> True
  (ChatSubject (GroupChat _), TopicLock _)       -> True
  (ChatSubject (GroupChat _), VoiceStateValue _) -> True
  (ChatSubject (GroupChat _), Joined False)      -> True
  (ChatSubject (GroupChat _), SelfName _)        -> True
  (PeerSubject (GroupChat _) _, RoleValue _)     -> True
  (PeerSubject (GroupChat _) _, Present False)   -> True
  _                                              -> False

-- | Current values per subject, keyed by value tag.
newtype Facts = Facts (Map Subject (Map Word64 Value))
  deriving (Eq, Show)

noFacts :: Facts
noFacts = Facts Map.empty

factsOf :: Subject -> Facts -> [Value]
factsOf s (Facts m) = maybe [] Map.elems (Map.lookup s m)

allFacts :: Facts -> [(Subject, Value)]
allFacts (Facts m) = [(s, v) | (s, vs) <- Map.toList m, v <- Map.elems vs]

setFact :: Subject -> Value -> Facts -> Facts
setFact s v (Facts m) = Facts (Map.insertWith Map.union s (Map.singleton (valueKind v) v) m)

-- | Apply incoming live fact updates. @Present False@ removes the subject.
updateFacts :: [(Subject, Value)] -> Facts -> Facts
updateFacts updates facts = foldl step facts updates
  where
    step (Facts m) (s, Present False) = Facts (Map.delete s m)
    step f (s, v)                     = setFact s v f
