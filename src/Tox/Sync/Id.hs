{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | 32-byte identifiers for keys, events, graphs, blobs, and chats.
module Tox.Sync.Id
  ( Bytes32 (..)
  , keyCodec
  , PublicKey (..)
  , EventId (..)
  , GraphId (..)
  , BlobId (..)
  , ChatId (..)
  , eventIdOf
  , blobIdOf
  , accountGraph
  , friendGraph
  , chatGraph
  ) where

import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString    as BS
import           Data.Proxy         (Proxy (..))
import           Data.Schema.Codec  (Codec (..), FixedBytes, HasCodec (..),
                                     invmap, schemaOf, unFixedBytes)
import           GHC.Generics       (Generic)

-- | Keys, hashes, and chat IDs must be exactly 32 bytes.
newtype Bytes32 = Bytes32 BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec Bytes32 where
  codec = Codec
    { codecSchema = schemaOf (Proxy :: Proxy (FixedBytes 32))
    , codecPut = \(Bytes32 k) -> codecPut codec k
    , codecGet = Bytes32 . unFixedBytes <$> codecGet (codec :: Codec (FixedBytes 32))
    , codecDefault = Nothing
    , codecKnows = Nothing
    }

-- | Codec helper for newtypes wrapping a 32-byte 'BS.ByteString'.
keyCodec :: (BS.ByteString -> a) -> (a -> BS.ByteString) -> Codec a
keyCodec to' from' = invmap (\(Bytes32 k) -> to' k) (Bytes32 . from') codec

-- | Public key of an account, friend, device, or peer.
newtype PublicKey = PublicKey BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec PublicKey where
  codec = keyCodec PublicKey (\(PublicKey k) -> k)

-- | SHA-256 hash of an encoded event.
newtype EventId = EventId BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec EventId where
  codec = keyCodec EventId (\(EventId k) -> k)

newtype GraphId = GraphId BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec GraphId where
  codec = keyCodec GraphId (\(GraphId k) -> k)

-- | SHA-256 hash of a file blob.
newtype BlobId = BlobId BS.ByteString
  deriving (Eq, Ord, Show)

instance HasCodec BlobId where
  codec = keyCodec BlobId (\(BlobId k) -> k)

-- | Serialised as @[kind, id]@: 0 for groups, 1 for conferences.
data ChatId = GroupChat BS.ByteString | ConferenceChat BS.ByteString
  deriving (Eq, Ord, Show)

data Chat = Group Bytes32 | Conference Bytes32
  deriving (Generic)

instance HasCodec Chat

instance HasCodec ChatId where
  codec = invmap fromChat toChat codec
    where
      fromChat (Group (Bytes32 i))      = GroupChat i
      fromChat (Conference (Bytes32 i)) = ConferenceChat i
      toChat (GroupChat i)      = Group (Bytes32 i)
      toChat (ConferenceChat i) = Conference (Bytes32 i)

eventIdOf :: BS.ByteString -> EventId
eventIdOf = EventId . SHA256.hash

blobIdOf :: BS.ByteString -> BlobId
blobIdOf = BlobId . SHA256.hash

graphOf :: [BS.ByteString] -> GraphId
graphOf = GraphId . SHA256.hash . BS.concat

accountGraph :: PublicKey -> GraphId
accountGraph (PublicKey account) = graphOf ["account", account]

friendGraph :: PublicKey -> PublicKey -> GraphId
friendGraph (PublicKey account) (PublicKey friend) = graphOf ["friend", account, friend]

chatGraph :: ChatId -> GraphId
chatGraph (GroupChat i)      = graphOf ["group", i]
chatGraph (ConferenceChat i) = graphOf ["conference", i]
