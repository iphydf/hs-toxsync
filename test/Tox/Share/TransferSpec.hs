module Tox.Share.TransferSpec (spec) where

import           Control.Exception    (evaluate)
import qualified Data.ByteString      as BS
import           Data.List            (partition, sortOn)
import           Data.Maybe           (fromMaybe)
import           Data.Word            (Word16)
import           System.Random        (StdGen, mkStdGen, uniformR)
import           Test.Hspec

import           Tox.Share.Closures   (closures)
import           Tox.Share.Congestion (Seconds)
import           Tox.Share.Packet     (Channel (..), FileKind (..), Packet (..),
                                       decode, encode, lossless)
import           Tox.Share.Transfer

data Side = A | B
  deriving (Eq, Ord, Show)

other :: Side -> Side
other A = B
other B = A

-- | Simulated link parameters for lossy packets (base delay, drop probability,
-- duplication probability, and maximum jitter). Lossless packets are always
-- delivered in order.
data Link = Link
  { delay  :: Seconds
  , loss   :: Double
  , twice  :: Double
  , jitter :: Seconds
  }

data Run = Run
  { transfers :: Side -> Transfers Side
  , wire      :: [(Seconds, Side, Packet)]
  , outputs   :: [(Seconds, Side, Output Side)]
  , gen       :: StdGen
  , dropping  :: Maybe Word16
  }

payload :: BS.ByteString
payload = BS.pack (take 300000 (cycle [0 .. 250]))

-- | Simulate sending 'payload' from A to B (which accepts every offer), ticking
-- both sides at the given interval until completion or timeout.
simulate :: Link -> Seconds -> Seconds -> Run
simulate = simulateLosing Nothing payload

-- | Like 'simulate', but optionally drops the first transmission of a specific
-- data sequence number.
simulateLosing :: Maybe Word16 -> BS.ByteString -> Link -> Seconds -> Seconds -> Run
simulateLosing lostSeq file link step end = go 0 (foldl (emit 0 A) run0 (snd offered))
  where
    offered = startedWith file
    fresh s = new 0 1369 (mkStdGen (if s == A then 1 else 2))
    run0 = Run (\s -> if s == A then fst offered else fresh B) [] [] (mkStdGen 3) lostSeq
    go now r
      | now > end || sent r = r
      | otherwise =
          let (due, later) = partition (\(t, _, _) -> t <= now) (wire r)
              r1 = foldl (\acc (_, to, p) -> handle now to (receive now (other to) p (transfers acc to)) acc) r { wire = later } (sortOn (\(t, _, _) -> t) due)
          in go (now + step) (foldl (\acc s -> handle now s (tick now (transfers acc s)) acc) r1 [A, B])
    sent r = not (null [() | (_, _, Sent {}) <- outputs r])
    handle now s (t, outs) r = foldl (emit now s) r { transfers = \x -> if x == s then t else transfers r x } outs
    emit now s r o = case o of
      Send to p ->
        let bytes = encode p
            p' = fromMaybe (error "undecodable") (decode Private bytes)
            (lost, g1) = uniformR (0, 1) (gen r)
            (dup, g2) = uniformR (0, 1) g1
            (late, g3) = uniformR (0, jitter link) g2
            dropped = case p' of
              Data _ sequ _ -> Just sequ == dropping r
              _             -> False
            copies
              | dropped = []
              | lossless p' = [now + delay link]
              | lost < loss link = []
              | dup < twice link = [now + delay link + late, now + delay link + late / 2]
              | otherwise = [now + delay link + late]
        in r { wire = wire r <> [(t, to, p') | t <- copies], gen = g3, outputs = outputs r <> [(now, s, o)], dropping = if dropped then Nothing else dropping r }
      Offered from i _ _ _ ->
        handle now s (accept now from i (transfers r s)) r { outputs = outputs r <> [(now, s, o)] }
      _ -> r { outputs = outputs r <> [(now, s, o)] }

received :: Run -> BS.ByteString
received r = BS.concat [bytes | (_, B, Got _ _ _ bytes) <- outputs r]

ended :: Run -> [(Side, Output Side)]
ended r = [(s, o) | (_, s, o) <- outputs r, isEnd o]
  where
    isEnd (Sent {})     = True
    isEnd (Received {}) = True
    isEnd _             = False

-- | Initial transfer state for peer A after offering 'payload' to B.
started :: (Transfers Side, [Output Side])
started = startedWith payload

-- | Initial transfer state for peer A after offering an arbitrary file to B.
startedWith :: BS.ByteString -> (Transfers Side, [Output Side])
startedWith file = maybe (error "no transfer") snd $
  start 0 B (FileKind 9) (BS.replicate 20 7) (fromIntegral (BS.length file)) (\off n -> BS.take n (BS.drop (fromIntegral off) file)) (new 0 1369 (mkStdGen 1))

-- | Initial transfer state for peer B after accepting transfer 0 from A.
taken :: Transfers Side
taken = fst (accept 0 A 0 (fst (receive 0 A (Init (FileKind 9) 300000 0 (BS.replicate 20 7)) (new 0 1369 (mkStdGen 2)))))

spec :: Spec
spec = do
  it "transfers a complete file over a lossless link" $ do
    let r = simulate (Link 0.05 0 0 0) 0.005 30
    (BS.length (received r), received r == payload) `shouldBe` (BS.length payload, True)
    ended r `shouldBe` [(B, Received A 0 True), (A, Sent B 0 True)]

  it "transfers a complete file despite packet loss, duplication, and reordering" $ do
    let r = simulate (Link 0.05 0.1 0.05 0.03) 0.005 120
    (BS.length (received r), received r == payload) `shouldBe` (BS.length payload, True)
    ended r `shouldBe` [(B, Received A 0 True), (A, Sent B 0 True)]

  it "transfers a large file when an early packet is dropped" $ do
    let file = BS.pack (take 3000000 (cycle [0 .. 250]))
        r = simulateLosing (Just 5) file (Link 0.05 0 0 0) 0.005 60
    ended r `shouldBe` [(B, Received A 0 True), (A, Sent B 0 True)]
    received r == file `shouldBe` True

  it "retries unanswered INIT packets 8 times before aborting" $ do
    let (_, outs) = foldl (\(t, os) now -> (<> os) <$> tick now t) started [1 .. 300]
    length [() | Send _ Init {} <- outs] `shouldBe` 8
    [o | o@Sent {} <- outs] `shouldBe` [Sent B 0 False]

  it "buffers at most 1024 out-of-order packets past a gap" $ do
    let flooded = foldl (\t sequ -> fst (receive 1 A (Data 0 sequ (BS.replicate 1000 1)) t)) taken [1 .. 5000]
    held flooded `shouldBe` 1023 * 1000

  it "retains no thunk chains across ticks" $ do
    let r = simulate (Link 0.05 0 0 0) 0.005 30
    later <- evaluate (foldl (\t now -> fst (tick now t)) (transfers r A) [31 .. 1030])
    closures 1000 later >>= (`shouldSatisfy` (< 100))

  it "becomes inactive after declining an offer" $ do
    let offered = fst (receive 0 A (Init (FileKind 9) 300000 0 (BS.replicate 20 7)) (new 0 1369 (mkStdGen 2)))
    (active offered, active (decline A 0 offered)) `shouldBe` (True, False)

  it "aborts active transfers when a peer leaves" $ do
    snd (leave B (fst started)) `shouldBe` [Sent B 0 False]
    snd (leave A taken) `shouldBe` [Received A 0 False]
