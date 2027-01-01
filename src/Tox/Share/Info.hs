{-# LANGUAGE StrictData #-}
-- | File metadata for the SHA1 swarm (file name, total size, and per-chunk
-- SHA1 hashes). The SHA1 hash of the encoded 'Info' is used as the file ID.
module Tox.Share.Info
  ( Info (..)
  , decode
  , encode
  , hash
  , sha1
  , chunkSizeFor
  , chunkLength
  , chunkCount
  , chunkHash
  , chunks
  ) where

import           Control.Monad           (guard)
import qualified Crypto.Hash.SHA1        as SHA1
import           Data.Bits               (countLeadingZeros, shiftL)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy    as BL
import           Data.Word               (Word32, Word64)

data Info = Info
  { name      :: BS.ByteString
  , size      :: Word64
  , chunkSize :: Word32
  , hashes    :: BS.ByteString
    -- ^ Concatenated 20-byte SHA1 chunk hashes. This stays as a single
    -- 'BS.ByteString' because a peer can send up to 'Tox.Share.Swarm.maxInfo'
    -- bytes of metadata.
  } deriving (Eq, Show)

sha1 :: BS.ByteString -> BS.ByteString
sha1 = SHA1.hash

-- | Compute the file ID (SHA1 of the encoded info).
hash :: Info -> BS.ByteString
hash = sha1 . encode

-- | Encode the file info. The name field is always 256 bytes (truncated or
-- zero-padded).
encode :: Info -> BS.ByteString
encode i = BL.toStrict . B.toLazyByteString $ B.byteString padded <> B.word64LE (size i) <> B.word32LE (chunkSize i) <> B.byteString (hashes i)
  where padded = BS.take 256 (name i <> BS.replicate 256 0)

-- | Decode file metadata. This returns 'Nothing' if the chunk count does not
-- exactly cover the total size, so every chunk length is well-defined.
decode :: BS.ByteString -> Maybe Info
decode bytes = do
  guard (BS.length bytes >= 268 && (BS.length bytes - 268) `mod` 20 == 0)
  let i = Info (BS.takeWhile (/= 0) (BS.take 256 bytes)) (le (BS.take 8 (BS.drop 256 bytes))) (le (BS.take 4 (BS.drop 264 bytes))) (BS.drop 268 bytes)
      count = fromIntegral (chunkCount i) :: Word64
  guard (chunkSize i > 0 && size i > 0 && count == (size i + fromIntegral (chunkSize i) - 1) `div` fromIntegral (chunkSize i))
  pure i
  where
    le :: Num a => BS.ByteString -> a
    le = BS.foldr (\b n -> fromIntegral b + 256 * n) 0

-- | Choose a chunk size for the given file size (matching NGCFT1): 32 KiB up
-- to 512 KiB, 4 MiB at 2 GiB and above, and the next power of two above linear
-- interpolation in between.
chunkSizeFor :: Word64 -> Word32
chunkSizeFor fileSize
  | fileSize <= low = 32 * 1024
  | fileSize >= high = 4 * 1024 * 1024
  | otherwise = nextPowerOfTwo (floor ((1 - t) * 32 * 1024 + t * 4 * 1024 * 1024))
  where
    low = 512 * 1024
    high = 2 * 1024 * 1024 * 1024
    t = fromIntegral (fileSize - low) / fromIntegral high :: Double
    nextPowerOfTwo :: Word64 -> Word32
    nextPowerOfTwo x = fromIntegral (1 `shiftL` (64 - countLeadingZeros (x - 1)) :: Word64)

-- | Return the byte length of chunk @n@. The final chunk may be shorter than
-- 'chunkSize'.
chunkLength :: Info -> Int -> Int
chunkLength i n
  | n + 1 == chunkCount i = fromIntegral (size i - fromIntegral n * fromIntegral (chunkSize i))
  | otherwise = fromIntegral (chunkSize i)

chunkCount :: Info -> Int
chunkCount = (`div` 20) . BS.length . hashes

chunkHash :: Info -> Int -> Maybe BS.ByteString
chunkHash i n
  | n >= 0 && n < chunkCount i = Just (BS.take 20 (BS.drop (20 * n) (hashes i)))
  | otherwise = Nothing

chunks :: Info -> [BS.ByteString]
chunks i = [BS.take 20 (BS.drop (20 * n) (hashes i)) | n <- [0 .. chunkCount i - 1]]
