-- | Inspect heap retention for a Haskell value.
module Tox.Share.Closures (closures) where

import           GHC.Exts.Heap (allClosures, asBox, getBoxedClosureData)

-- | Count reachable heap closures up to a limit. Shared closures can be counted
-- more than once if reached by multiple paths.
closures :: Int -> a -> IO Int
closures limit = go 0 . pure . asBox
  where
    go n [] = pure n
    go n (box : boxes)
      | n >= limit = pure n
      | otherwise = getBoxedClosureData box >>= go (n + 1) . (<> boxes) . allClosures
