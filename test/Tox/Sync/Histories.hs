{-# LANGUAGE OverloadedStrings #-}
-- | Histories of several devices in several graphs, for comparing the store
-- with its replacements.
module Tox.Sync.Histories
  ( alice
  , devices
  , lab
  , graphIds
  , Step (..)
  , history
  , arriving
  ) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (foldl', nub, sortOn)
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (mapMaybe)
import           Test.QuickCheck

import           Tox.Sync.Event
import           Tox.Sync.Id
import           Tox.Sync.Store

alice :: PublicKey
alice = PublicKey (BS.replicate 32 0xa1)

devices :: [PublicKey]
devices = alice : [PublicKey (BS.replicate 32 b) | b <- [0xa2, 0xa3]]

lab :: GraphId
lab = chatGraph (GroupChat (BS.replicate 32 0x31))

graphIds :: [GraphId]
graphIds = lab : [chatGraph (GroupChat (BS.replicate 32 b)) | b <- [0x32, 0x33]]

-- | The next thing one device does.
data Step
  = Write Int Int
    -- ^ A message by a device in a graph.
  | Across Int Int Int
    -- ^ Like 'Write', with the heads of a second graph as parents too.
  | Skewed Int Int
    -- ^ An event with the wrong rank for its parents.
  | Take Int [Int]
    -- ^ A device takes some of the events written so far.
  deriving (Show)

instance Arbitrary Step where
  arbitrary = frequency
    [ (6, Write <$> pick <*> pick)
    , (1, Across <$> pick <*> pick <*> pick)
    , (1, Skewed <$> pick <*> pick)
    , (3, Take <$> pick <*> listOf (choose (0, 200)))
    ]
    where pick = choose (0, 2)

-- | Get the bytes the devices wrote, in order. Devices take events from each
-- other, so graphs branch and merge.
history :: [Step] -> [BS.ByteString]
history = reverse . snd . foldl' step (Map.fromList [(d, emptyStore) | d <- [0 .. 2]], [])
  where
    step (stores, written) s = case s of
      Write d g -> let (_, bytes, store') = create (graphIds !! g) (devices !! d) time (message d) (stores Map.! d)
                   in (Map.insert d store' stores, bytes : written)
      Across d g h -> crafted d g (headsOf (graphIds !! h) (stores Map.! d)) 1
      Skewed d g -> crafted d g [] 5
      Take d picks ->
        let wanted = [written !! (length written - 1 - p) | p <- picks, p < length written]
            store' = foldl' (\st b -> either (const st) snd (insert b st)) (stores Map.! d) wanted
        in (Map.insert d store' stores, written)
      where
        time = fromIntegral (length written)
        message d = Received Nothing "Bob" (BS8.pack (show (d, length written))) Normal
        crafted d g extra jump =
          let store = stores Map.! d
              parents = nub (headsOf (graphIds !! g) store ++ extra)
              ranks = mapMaybe (fmap eventRank . (`lookupEvent` store)) parents
              rank = if null ranks then jump - 1 else maximum ranks + jump
              bytes = encodeEvent (Event (graphIds !! g) (devices !! d) parents rank time (message d))
          in (Map.insert d (either (const store) snd (insert bytes store)) stores, bytes : written)

-- | Put the events in the order of these keys, some twice.
arriving :: [Int] -> [Bool] -> [BS.ByteString] -> [BS.ByteString]
arriving keys twice bytes = map snd (sortOn fst (zip (zip (keys ++ repeat maxBound) [0 :: Int ..]) withCopies))
  where withCopies = concat [if copied then [b, b] else [b] | (b, copied) <- zip bytes (twice ++ repeat False)]

