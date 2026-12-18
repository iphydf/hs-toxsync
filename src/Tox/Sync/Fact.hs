{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
-- | What Tox says about the account, friends, chats and their members, as
-- values of subjects. A wish is a fact a device wants to be true.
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

-- | A call's state, as the home has it.
data CallState
  = NoCall
  | Ringing Bool
    -- ^ At the home, for a device to answer, with video or not.
  | Answered
    -- ^ Going on through one of the account's devices.
  deriving (Eq, Show, Generic)

instance HasCodec CallState

-- | A subject has at most 1 value of each kind (its tag on the wire).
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
    -- ^ An empty password means none.
  | TopicLock Bool
  | VoiceStateValue VoiceState
  | Joined Bool
  | SelfName Text
    -- ^ Our name in a chat, if it has its own.
  | Present Bool
  | Address BS.ByteString
  | CallValue CallState
  | CallRelay Bool
    -- ^ The home connects devices to the account's calls.
  | SelfKey PublicKey
    -- ^ Our key in a group (each group has its own).
  | Avatar (Maybe BlobId)
  | LastOnline Word64
    -- ^ When an offline friend was last online (milliseconds since the epoch).
  | UnknownValue Unrecognised
    -- ^ From a newer version, or with an unknown Tox value.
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

-- | Check if a fact changes rarely enough to be history, so we keep it as an
-- event. The rest are live, and only sent within a session.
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

-- | Check if a device may wish for it, i.e. the home can make Tox match it.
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

-- | Each subject's value of each kind.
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

-- | Take in live facts. @Present False@ drops a subject.
updateFacts :: [(Subject, Value)] -> Facts -> Facts
updateFacts updates facts = foldl step facts updates
  where
    step (Facts m) (s, Present False) = Facts (Map.delete s m)
    step f (s, v)                     = setFact s v f
