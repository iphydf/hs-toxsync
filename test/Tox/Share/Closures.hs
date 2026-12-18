-- | Check what a value holds in memory.
module Tox.Share.Closures (closures) where

import           GHC.Exts.Heap (allClosures, asBox, getBoxedClosureData)

-- | Count the values and thunks inside a value until we reach a limit. This
-- counts shared ones each time.
closures :: Int -> a -> IO Int
closures limit = go 0 . pure . asBox
  where
    go n [] = pure n
    go n (box : boxes)
      | n >= limit = pure n
      | otherwise = getBoxedClosureData box >>= go (n + 1) . (<> boxes) . allClosures
