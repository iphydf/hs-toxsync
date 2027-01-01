{-# LANGUAGE OverloadedStrings #-}
module Tox.Sync.ReplicaSpec (spec) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (nub)
import qualified Data.List             as List
import           Data.Maybe            (fromMaybe)
import qualified Data.Set              as Set
import           Test.Hspec

import           Tox.Sync.Event
import           Tox.Sync.Histories    (alice, at, lab)
import           Tox.Sync.Id
import           Tox.Sync.Protocol
import           Tox.Sync.Replica
import           Tox.Sync.Session
import           Tox.Sync.Store

phone, laptop :: PublicKey
phone = PublicKey (BS.replicate 32 0xb1)
laptop = PublicKey (BS.replicate 32 0xb2)

account :: GraphId
account = accountGraph alice

-- | Append @n@ sequential events to a graph.
written :: Int -> GraphId -> PublicKey -> EventStore -> EventStore
written n g by store = List.foldl' step store [1 .. n]
  where
    step s i = let (_, _, s') = create g by (at (storedCount s)) (said i) s in s'
    -- Pad messages so a full 'History' response spans multiple 'Events' batches.
    said i = Received Nothing "Bob" (BS8.pack (show i) <> BS.replicate 80 0x2e) Normal

-- | Copy all events from one store into another.
taking :: EventStore -> EventStore -> EventStore
taking from store = List.foldl' (\s b -> either (const s) snd (insert b s)) store
  [b | g <- storeGraphs from, i <- reverse (idsIn g from), Just b <- [eventBytes i from]]

-- | Home store with a long account graph, an offline laptop branch that merges
-- far back in history, and a conversation graph.
home :: EventStore
home = written 150 lab alice . written 700 account alice . taking branch . written 700 account alice $ start
  where
    start = written 300 account alice emptyStore
    branch = written 100 account laptop start

-- | Home store with a newest event referencing a missing parent.
orphaned :: EventStore
orphaned = either (const store) snd (insert (encodeEvent orphan) store)
  where
    store = written 20 account alice emptyStore
    orphan = Event account laptop [EventId (BS.replicate 32 0xee)] 30 (at (0 :: Int)) (Received Nothing "Bob" "late" Normal)

-- | Recorded session trace between a new phone replica and the home (messages
-- arrive in order).
data Talk = Talk
  { talkAsked   :: [SessionMessage]
  , talkHistory :: [BS.ByteString]
    -- ^ All events delivered in 'History' replies.
  , talkSent    :: Int
    -- ^ Total number of events sent by the home.
  , talkPhone   :: Replica
  }

talk :: EventStore -> Replica -> Talk
talk store = go (2000 :: Int) [hello] . Talk [] [] 0
  where
    go 0 _ t = t
    go _ [] t = t
    go n (m : waiting) t =
      let (asked, phone') = received m (talkPhone t)
          answers = [(a, answer store a) | a <- asked]
          events ms = concat [es | Events es <- ms]
      in go (n - 1) (waiting ++ concatMap snd answers) t
           { talkAsked = talkAsked t ++ asked
           , talkHistory = talkHistory t ++ concat [events ms | (History {}, ms) <- answers]
           , talkSent = talkSent t + length (events (concatMap snd answers))
           , talkPhone = phone'
           }

spec :: Spec
spec = describe "a replica" $ do
  let t = talk home (newReplica phone alice emptyStore)
      kept = fromMaybe emptyStore (replicaKept (talkPhone t))

  it "syncs the entire account graph and the latest page of a chat" $
    (countIn account kept, countIn lab kept) `shouldBe` (countIn account home, 51)

  it "receives each history event at most once" $
    length (talkHistory t) `shouldBe` Set.size (Set.fromList (talkHistory t))

  it "requests each missing parent omitted by history at most once" $ do
    let below = Set.fromList [i | History _ ids _ <- talkAsked t, i <- ids]
        wanted = [i | Want is <- talkAsked t, i <- is, Set.notMember i below]
    (null wanted, wanted) `shouldBe` (False, nub wanted)

  it "avoids redundant event transfers" $
    talkSent t `shouldSatisfy` (<= storedCount kept + length (talkAsked t))

  it "requests an unknown missing parent at most once" $ do
    let end = talk orphaned (newReplica phone alice emptyStore)
        asked = talkAsked end
    (length [() | History {} <- asked], [i | Want is <- asked, i <- is, not (member i orphaned)])
      `shouldBe` (1, [EventId (BS.replicate 32 0xee)])
    fst (older account (talkPhone end)) `shouldBe` []

  it "requests the previous page before the oldest known chat events" $
    [(limit, length ids) | History _ ids limit <- fst (older lab (talkPhone t))] `shouldBe` [(50, 1)]
