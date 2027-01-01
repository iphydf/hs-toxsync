{-# LANGUAGE StrictData #-}
-- | Framing and reassembly of sync messages over Tox custom lossless packets.
module Tox.Sync.Frame
  ( packetId
  , maxMessage
  , frames
  , Reassembler
  , reassembler
  , push
  ) where

import           Data.Bits       ((.&.), (.|.))
import qualified Data.ByteString as BS
import           Data.Word       (Word8)

packetId :: Word8
packetId = 0xb0

maxMessage :: Int
maxMessage = 1024 * 1024

flagFinal, flagFirst :: Word8
flagFinal = 1
flagFirst = 2

-- | Maximum payload bytes per Tox custom packet after the 2-byte header.
maxPayload :: Int
maxPayload = 1373 - 2

-- | Split a sync message into framed packets. The first frame sets 'flagFirst'
-- and the last frame sets 'flagFinal'.
frames :: BS.ByteString -> [BS.ByteString]
frames message = zipWith frame [0 ..] chunks
  where
    chunks = takeWhile (not . BS.null) (map (\i -> BS.take maxPayload (BS.drop (i * maxPayload) message)) [0 ..])
    lastChunk = length chunks - 1
    frame i chunk = BS.cons packetId (BS.cons (flags i) chunk)
    flags i = (if i == (0 :: Int) then flagFirst else 0) .|. (if i == lastChunk then flagFinal else 0)

-- | Reassembly buffer holding accumulated frames, total byte count, and
-- whether we are discarding the remainder of an oversized message.
data Reassembler = Reassembler [BS.ByteString] Int Bool

reassembler :: Reassembler
reassembler = Reassembler [] 0 False

-- | Feed an incoming packet into the reassembler. This will return the
-- completed message once the final frame arrives.
push :: BS.ByteString -> Reassembler -> Either (String, Reassembler) (Maybe BS.ByteString, Reassembler)
push packet r@(Reassembler parts size discarding)
  | BS.length packet < 2 || BS.head packet /= packetId = Left ("Not a sync packet", r)
  | otherwise = step (if flags .&. flagFirst /= 0 then reassembler else Reassembler parts size discarding)
  where
    flags = BS.index packet 1
    payload = BS.drop 2 packet
    final = flags .&. flagFinal /= 0
    step (Reassembler ps n dropping)
      -- Discard remaining frames of an oversized message.
      | dropping = Right (Nothing, Reassembler [] 0 (not final))
      | n + BS.length payload > maxMessage = Left ("Sync message too long", Reassembler [] 0 (not final))
      | final = Right (Just (BS.concat (reverse (payload : ps))), reassembler)
      | otherwise = Right (Nothing, Reassembler (payload : ps) (n + BS.length payload) False)
