{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
-- | Messages of a sync session.
module Tox.Sync.Protocol
  ( SessionMessage (..)
  , CallAction (..)
  , HeadsDigest (..)
  , ProtocolVersion (..)
  , Features (..)
  , protocolVersion
  , accountSync
  , syncsAccounts
  , refusals
  , refuses
  , homeHello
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

-- | The feature bits of a 'Hello'.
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

-- | Feature bit in 'Hello'. We keep unknown bits, so a newer device's
-- features pass through.
accountSync :: Features
accountSync = Features 1

-- | Feature bit in the 'Hello' of a home. The home takes events from devices
-- that it can't carry out, and answers them with 'Refused'.
refusals :: Features
refusals = Features 2

-- | Same on 2 devices exactly when they have the same heads.
newtype HeadsDigest = HeadsDigest BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec HeadsDigest where
  codec = keyCodec HeadsDigest (\(HeadsDigest d) -> d)

headsDigest :: [EventId] -> HeadsDigest
headsDigest heads = HeadsDigest (SHA256.hash (BS.concat [i | EventId i <- sort heads]))

data CallAction
  = Connect Bool
    -- ^ Answer or place the call, with or without video. The home calls this
    -- device once it's connected.
  | HangUp
    -- ^ End the call, or decline it while ringing.
  deriving (Eq, Show, Generic)

instance HasCodec CallAction

data SessionMessage
  = Hello ProtocolVersion Features
  | Summary [(GraphId, HeadsDigest)]
  | Heads GraphId [EventId]
  | Want [EventId]
  | Events [BS.ByteString]
    -- ^ Encoded events, as stored.
  | History GraphId [EventId] Word64
    -- ^ Asks for ancestors of the events (up to the limit), newest first.
  | WantBlob BlobId
  | NoBlob BlobId
  | Facts [(Subject, Value)] Bool
    -- ^ Live facts (not stored). The flag means this is all of them.
  | Call PublicKey CallAction
    -- ^ From a device, about the call with a friend.
  | UnknownMessage Unrecognised
    -- ^ A message from a newer version, or with an unknown value inside.
  deriving (Eq, Show, Generic)

instance HasCodec SessionMessage where
  codec = genericCodecWith defaultSumOptions { sumLenience = UnknownTags }

syncsAccounts :: Features -> Bool
syncsAccounts = has accountSync

refuses :: Features -> Bool
refuses = has refusals

hello :: SessionMessage
hello = Hello protocolVersion accountSync

-- | A home's 'Hello'.
homeHello :: SessionMessage
homeHello = Hello protocolVersion (accountSync <> refusals)

encodeMessage :: SessionMessage -> BS.ByteString
encodeMessage = encode

-- | Decode a message. Return 'Nothing' for a message this version doesn't
-- know.
decodeMessage :: BS.ByteString -> Either String (Maybe SessionMessage)
decodeMessage = fmap known . first show . Codec.decode
  where
    known = \case
      UnknownMessage _ -> Nothing
      m                -> Just m
