{-# LANGUAGE StrictData #-}
-- | Per-file transfer byte totals and throughput rates.
module Tox.Share.Stats
  ( Tally
  , Stats (..)
  , empty
  , sent
  , received
  , tick
  , stats
  ) where

import qualified Data.Map.Strict as Map
import           Data.Maybe      (fromMaybe)
import           Data.Sequence   (Seq, (|>))
import qualified Data.Sequence   as Seq
import           Data.Word       (Word64)

import           Tox.Share.Swarm (FileId)

type Seconds = Double

newtype Tally = Tally (Map.Map FileId Way)

-- | Upload and download counters for a single file.
data Way = Way
  { up   :: Direction
  , down :: Direction
  }

data Direction = Direction
  { recent :: Seq (Seconds, Int)
    -- ^ Byte counts recorded during the last second (oldest first).
  , total  :: Word64
  }

data Stats = Stats
  { rateUp    :: Double
    -- ^ Upload throughput in bytes per second over the last second.
  , rateDown  :: Double
  , totalUp   :: Word64
  , totalDown :: Word64
  }
  deriving (Eq, Show)

empty :: Tally
empty = Tally Map.empty

-- | Record sent bytes for a file (including retransmissions).
sent :: Seconds -> FileId -> Int -> Tally -> Tally
sent now fid n = onFile fid (\w -> w { up = add now n (up w) })

received :: Seconds -> FileId -> Int -> Tally -> Tally
received now fid n = onFile fid (\w -> w { down = add now n (down w) })

onFile :: FileId -> (Way -> Way) -> Tally -> Tally
onFile fid f (Tally t) = Tally (Map.alter (Just . f . fromMaybe (Way none none)) fid t)
  where none = Direction Seq.empty 0

add :: Seconds -> Int -> Direction -> Direction
add now n d = Direction (recent d |> (now, n)) (total d + fromIntegral n)

-- | Drop samples older than one second. This keeps the recent window bounded so
-- memory will not grow.
tick :: Seconds -> Tally -> Tally
tick now (Tally t) = Tally (Map.map (\w -> Way (forget (up w)) (forget (down w))) t)
  where forget d = d { recent = lastSecond now (recent d) }

lastSecond :: Seconds -> Seq (Seconds, Int) -> Seq (Seconds, Int)
lastSecond now = Seq.dropWhileL ((<= now - 1) . fst)

stats :: Seconds -> FileId -> Tally -> Stats
stats now fid (Tally t) = maybe (Stats 0 0 0 0) (\w -> Stats (rate (up w)) (rate (down w)) (total (up w)) (total (down w))) (Map.lookup fid t)
  where
    rate = fromIntegral . sum . fmap snd . lastSecond now . recent
