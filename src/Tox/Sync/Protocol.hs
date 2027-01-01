{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
-- | Messages of a sync session.
module Tox.Sync.Protocol
  ( SessionMessage (..)
  , CallAction (..)
  , ReadMark (..)
  , HeadsDigest (..)
  , ProtocolVersion (..)
  , Features (..)
  , protocolVersion
  , accountSync
  , syncsAccounts
  , hello
  , headsDigest
  , encodeMessage
  , decodeMessage
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import           Data.Bifunctor     (first)
import           Data.Bits          ((.&.), (.|.))
import qualified Data.ByteString    as BS
import           Data.List          (sort)
import           Data.Schema.Codec  (HasCodec (..), Lenience (..),
                                     SumOptions (..), Unrecognised,
                                     defaultSumOptions, encode,
                                     genericCodecWith)
import qualified Data.Schema.Codec  as Codec
import           Data.Word          (Word64)
import           GHC.Generics       (Generic)

import           Tox.Sync.Fact
import           Tox.Sync.Id

newtype ProtocolVersion = ProtocolVersion Word64
  deriving (Eq, Ord, Show, Generic)

instance HasCodec ProtocolVersion

-- | Feature bitmask advertised in 'Hello'.
newtype Features = Features Word64
  deriving (Eq, Show, Generic)

instance HasCodec Features

instance Semigroup Features where
  Features a <> Features b = Features (a .|. b)

instance Monoid Features where
  mempty = Features 0

protocolVersion :: ProtocolVersion
protocolVersion = ProtocolVersion 1

has :: Features -> Features -> Bool
has (Features feature) (Features features) = features .&. feature /= 0

-- | Account sync feature bit in 'Hello'. Unknown bits are preserved so newer
-- devices can advertise additional capabilities.
accountSync :: Features
accountSync = Features 1

-- | SHA-256 digest of the sorted head IDs. Two devices will compute the same
-- digest iff they have the same heads.
newtype HeadsDigest = HeadsDigest BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec HeadsDigest where
  codec = keyCodec HeadsDigest (\(HeadsDigest d) -> d)

headsDigest :: [EventId] -> HeadsDigest
headsDigest heads = HeadsDigest (SHA256.hash (BS.concat [i | EventId i <- sort heads]))

data CallAction
  = Connect Bool
    -- ^ Answer or place a call ('True' for video). Once connected to the
    -- friend, the home calls this device to relay audio/video.
  | HangUp
    -- ^ End an active call or decline a ringing call.
  deriving (Eq, Show, Generic)

instance HasCodec CallAction

data ReadMark = ReadMark
  { readGraph :: GraphId
  , readRank  :: Word64
  , readEvent :: EventId
  } deriving (Eq, Ord, Show, Generic)

instance HasCodec ReadMark

data SessionMessage
  = Hello ProtocolVersion Features
  | Summary [(GraphId, HeadsDigest)]
  | Heads GraphId [EventId]
  | Want [EventId]
  | Events [BS.ByteString]
    -- ^ Raw encoded events preserved verbatim for content addressing.
  | History GraphId [EventId] Word64
    -- ^ Request up to @limit@ ancestors of the given events (newest first).
  | WantBlob BlobId
  | NoBlob BlobId
  | Facts [(Subject, Value)] Bool
    -- ^ Ephemeral live facts. If the flag is 'True', this replaces all prior
    -- live facts.
  | Call PublicKey CallAction
    -- ^ Call control action sent by a device for a friend call.
  | Read [ReadMark]
    -- ^ Highest read @(rank, event)@ per conversation, merged by 'max'.
  | UnknownMessage Unrecognised
    -- ^ Message from a newer protocol version or containing an unknown tag.
  deriving (Eq, Show, Generic)

instance HasCodec SessionMessage where
  codec = genericCodecWith defaultSumOptions { sumLenience = UnknownTags }

syncsAccounts :: Features -> Bool
syncsAccounts = has accountSync

hello :: SessionMessage
hello = Hello protocolVersion accountSync

encodeMessage :: SessionMessage -> BS.ByteString
encodeMessage = encode

-- | Decode a session message. If the tag is unknown (from a newer protocol
-- version), this will return 'Nothing'.
decodeMessage :: BS.ByteString -> Either String (Maybe SessionMessage)
decodeMessage = fmap known . first show . Codec.decode
  where
    known = \case
      UnknownMessage _ -> Nothing
      m                -> Just m
