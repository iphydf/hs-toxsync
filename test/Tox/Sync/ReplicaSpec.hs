{-# LANGUAGE OverloadedStrings #-}
module Tox.Sync.ReplicaSpec (spec) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (foldl', nub)
import           Data.Maybe            (fromMaybe)
import qualified Data.Set              as Set
import           Test.Hspec

import           Tox.Sync.Event
import           Tox.Sync.Histories    (alice, lab)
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

-- | Write this many events in a graph, each after all we have of it.
written :: Int -> GraphId -> PublicKey -> EventStore -> EventStore
written n g by store = foldl' step store [1 .. n]
  where
    step s i = let (_, _, s') = create g by (fromIntegral (storedCount s)) (said i) s in s'
    -- Long enough that a full 'History' answer needs two 'Events'.
    said i = Received Nothing "Bob" (BS8.pack (show i) <> BS.replicate 80 0x2e) Normal

-- | Take in all events of another store.
taking :: EventStore -> EventStore -> EventStore
taking from store = foldl' (\s b -> either (const s) snd (insert b s)) store
  [b | g <- storeGraphs from, i <- reverse (idsIn g from), Just b <- [eventBytes i from]]

-- | A long account that the laptop wrote a branch of while it was away, and
-- a chat. The branch joins much later than a 'History' answer goes back.
home :: EventStore
home = written 150 lab alice . written 700 account alice . taking branch . written 700 account alice $ start
  where
    start = written 300 account alice emptyStore
    branch = written 100 account laptop start

-- | A home that never got the parent of its newest event.
orphaned :: EventStore
orphaned = either (const store) snd (insert (encodeEvent orphan) store)
  where
    store = written 20 account alice emptyStore
    orphan = Event account laptop [EventId (BS.replicate 32 0xee)] 30 0 (Received Nothing "Bob" "late" Normal)

-- | A session of a new phone with the home. Messages arrive in the order
-- they were sent.
data Talk = Talk
  { talkAsked   :: [SessionMessage]
  , talkHistory :: [BS.ByteString]
    -- ^ The events of all 'History' answers.
  , talkSent    :: Int
    -- ^ How many events the home sent.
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

  it "gets the whole account and the latest of a chat" $
    (countIn account kept, countIn lab kept) `shouldBe` (countIn account home, 51)

  it "gets each event of a history once" $
    length (talkHistory t) `shouldBe` Set.size (Set.fromList (talkHistory t))

  it "asks for a parent that a history didn't bring once" $ do
    let below = Set.fromList [i | History _ ids _ <- talkAsked t, i <- ids]
        wanted = [i | Want is <- talkAsked t, i <- is, Set.notMember i below]
    (null wanted, wanted) `shouldBe` (False, nub wanted)

  it "is sent little more than it keeps" $
    talkSent t `shouldSatisfy` (<= storedCount kept + length (talkAsked t))

  it "asks once for what the home doesn't have" $ do
    let end = talk orphaned (newReplica phone alice emptyStore)
        asked = talkAsked end
    (length [() | History {} <- asked], [i | Want is <- asked, i <- is, not (member i orphaned)])
      `shouldBe` (1, [EventId (BS.replicate 32 0xee)])
    fst (older account (talkPhone end)) `shouldBe` []

  it "asks for the page before a chat's oldest events" $
    [(limit, length ids) | History _ ids limit <- fst (older lab (talkPhone t))] `shouldBe` [(50, 1)]
