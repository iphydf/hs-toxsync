{-# LANGUAGE StrictData #-}
-- | The wake-worthy events a home sent to devices in a session. The home
-- pushes an event to a device that doesn't confirm it in time.
module Tox.Sync.Wake
  ( Unconfirmed
  , confirmWithin
  , noneUnconfirmed
  , sent
  , confirmed
  , forget
  , nextDeadline
  , due
  ) where

import           Data.Int         (Int64)
import           Data.Map.Strict  (Map)
import qualified Data.Map.Strict  as Map

import           Tox.Sync.Id
import           Tox.Sync.Setting (Time, nearestTime, timeMillis)
import           Tox.Sync.Store   (EventStore, reaches)

-- | The time in milliseconds a device in a session has to confirm an event.
confirmWithin :: Int64
confirmWithin = 10000

-- | Per device, a list of event IDs with send times. The oldest comes first.
newtype Unconfirmed = Unconfirmed (Map PublicKey [(EventId, Time)])

noneUnconfirmed :: Unconfirmed
noneUnconfirmed = Unconfirmed Map.empty

-- | Note that a device was sent an event at a time.
sent :: PublicKey -> EventId -> Time -> Unconfirmed -> Unconfirmed
sent device event at (Unconfirmed m) = Unconfirmed (Map.insertWith (flip (++)) device [(event, at)] m)

-- | Mark the events up to some heads as confirmed by a device.
confirmed :: EventStore -> PublicKey -> [EventId] -> Unconfirmed -> Unconfirmed
confirmed store device heads (Unconfirmed m) = Unconfirmed (Map.update keep device m)
  where
    keep events = case filter (\(event, _) -> not (reaches heads event store)) events of
      []   -> Nothing
      rest -> Just rest

-- | Forget the events sent to a device, as when it's gone.
forget :: PublicKey -> Unconfirmed -> Unconfirmed
forget device (Unconfirmed m) = Unconfirmed (Map.delete device m)

deadline :: Time -> Time
deadline = nearestTime . (+ confirmWithin) . timeMillis

-- | Get the time of the next deadline.
nextDeadline :: Unconfirmed -> Maybe Time
nextDeadline (Unconfirmed m) = case [deadline at | (_, at) : _ <- Map.elems m] of
  []        -> Nothing
  deadlines -> Just (minimum deadlines)

-- | Drop the late events at a time and get the newest late event of every
-- device.
due :: Time -> Unconfirmed -> ([(PublicKey, EventId)], Unconfirmed)
due now (Unconfirmed m) =
  ( [(device, fst (last late)) | (device, (late@(_ : _), _)) <- Map.toList split]
  , Unconfirmed (Map.filter (not . null) (snd <$> split)) )
  where
    split = span ((<= now) . deadline . snd) <$> m
