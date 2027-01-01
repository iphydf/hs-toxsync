{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Decide when a home sends a push notification for new events, and to which
-- devices. The rules are in @account-sync.md@.
module Tox.Sync.Wake
  ( Priority (..)
  , Push (..)
  , Outcome (..)
  , Alerts
  , answerWithin
  , noAlerts
  , register
  , sessionStarted
  , sessionEnded
  , used
  , markedRead
  , recorded
  , received
  , answered
  , due
  , next
  , sent
  ) where

import           Data.Int          (Int64)
import           Data.List         (partition, sortOn)
import           Data.Map.Strict   (Map)
import qualified Data.Map.Strict   as Map
import           Data.Maybe        (catMaybes, fromMaybe, mapMaybe)
import qualified Data.Text         as Text
import           Data.Word         (Word64)

import           Tox.Sync.Event    (Content (..), Event (..), Since (..))
import           Tox.Sync.Fact     (Subject (ChatSubject), Value (Joined))
import           Tox.Sync.Id
import           Tox.Sync.Protocol (ReadMark (..),
                                    SessionMessage (Heads, Summary),
                                    headsDigest)
import           Tox.Sync.Setting  (Kept (..), Scope (ConversationScope),
                                    Setting (Mute), Time, nearestTime,
                                    timeMillis)
import           Tox.Sync.Store    (EventStore, headsOf, lookupEvent, reaches)

-- All times below are in milliseconds.

seconds, minutes :: Int64 -> Int64
seconds = (* 1000)
minutes = seconds . (* 60)

-- | How long a device in a session has to confirm an event. Other devices also
-- have to wait this long if the user is active somewhere else.
confirmWithin :: Int64
confirmWithin = seconds 10

-- | The user counts as active for this long after an action.
activeFor :: Int64
activeFor = minutes 5

-- | Pause after each push to a device. Push services only keep the last push if
-- the next one comes too soon.
pause :: Int64
pause = seconds 5

-- | A push fails if there is no answer within this time. We ignore any answer
-- after that, so cancel the request.
answerWithin :: Int64
answerWithin = seconds 30

-- | Delay of a chat after a push. We double it for each push until it reaches
-- the longest delay for this kind of chat.
firstDelay, longestFriendDelay, longestGroupDelay :: Int64
firstDelay = seconds 10
longestFriendDelay = minutes 1
longestGroupDelay = minutes 15

-- | Delay of a device after a failed push. We double it for each failure.
firstRetry, longestRetry :: Int64
firstRetry = minutes 1
longestRetry = minutes 15

-- | We don't push older events.
maxAge :: Int64
maxAge = minutes (24 * 60)

-- | Maximum number of waiting events per chat. Previews don't have room for
-- more.
maxAlerts :: Int
maxAlerts = 128

-- | How much the user wants to hear from a chat.
data Priority
  = Muted
    -- ^ Nothing, e.g. because the chat is muted.
  | Group
    -- ^ Pushes for groups and conferences can wait longer.
  | Friend
  deriving (Eq, Show)

-- | A push that tells a device about events in a chat.
data Push = Push
  { pushDevice :: PublicKey
  , pushChat   :: GraphId
  , pushEvents :: [EventId]
    -- ^ Oldest first.
  } deriving (Eq, Show)

-- | Answer of a push service.
data Outcome
  = Accepted
  | Gone
    -- ^ The push service no longer knows the endpoint.
  | Failed (Maybe Int64)
    -- ^ Contains the milliseconds to wait if the push service gave a time.
  deriving (Eq, Show)

data Kind
  = Message
    -- ^ This includes files and missed calls.
  | Call
    -- ^ A call that is still ringing.
  | Request
    -- ^ A friend request or an invite. Reading the chat doesn't answer it.
  deriving (Eq)

-- | An event not yet confirmed by a device.
data Alert = Alert
  { alertEvent   :: EventId
  , alertGraph   :: GraphId
    -- ^ Graph of the event. For an invite, this is the account and not the chat
    -- with the friend.
  , alertRank    :: Word64
  , alertKind    :: Kind
  , alertWritten :: Time
  , alertDue     :: Time
  , alertSending :: Bool
    -- ^ True if the current push contains this event.
  }

-- | A delay that doubles every time.
data Delay = Delay
  { delayUntil :: Maybe Time
  , delayNext  :: Int64
  }

data Chat = Chat
  { chatAlerts   :: [Alert]
    -- ^ Oldest first.
  , chatLongest  :: Int64
  , chatMessages :: Delay
  , chatCalls    :: Delay
  }

-- | A device with an endpoint.
data Target = Target
  { targetInSession :: Bool
  , targetGone      :: Bool
    -- ^ The push service no longer knows the endpoint. We try it again when the
    -- device is back.
  , targetChats     :: Map GraphId Chat
  , targetSending   :: Maybe (Push, Time)
    -- ^ The current push with its start time.
  , targetPaused    :: Maybe Time
  , targetRetry     :: Delay
  }

-- | Decides which events a home pushes to the devices of an account. Homes
-- without endpoints do almost no work here.
data Alerts = Alerts
  { alertsAccount :: PublicKey
  , alertsTargets :: Map PublicKey Target
  , alertsUsed    :: Map PublicKey Time
    -- ^ The last time that the user did something on a device or in the home.
  }

noAlerts :: PublicKey -> Alerts
noAlerts account = Alerts account Map.empty Map.empty

-- | Add a device that has an endpoint. Homes need to do this for all endpoints
-- when they start. After that, 'recorded' does it.
register :: PublicKey -> Bool -> Alerts -> Alerts
register device inSession a = a { alertsTargets = Map.alter (Just . again . fromMaybe new) device (alertsTargets a) }
  where
    new = Target inSession False Map.empty Nothing Nothing (Delay Nothing firstRetry)
    -- The current push uses the old endpoint.
    again t = (tryAgain t) { targetSending = Nothing }

sessionStarted :: PublicKey -> Time -> Alerts -> Alerts
sessionStarted device now = onTarget device $ \t ->
  -- It's about to get all events.
  eachChat (waitUntil (after confirmWithin now)) (tryAgain t) { targetInSession = True }

sessionEnded :: PublicKey -> Alerts -> Alerts
sessionEnded device = onTarget device $ \t -> t { targetInSession = False }

-- | Note that the user did something on a device, or in the home if the key is
-- that of the account. We only need this for things that don't write events.
used :: PublicKey -> Time -> Alerts -> Alerts
used who now a = a { alertsUsed = Map.insert who now (alertsUsed a) }

-- | Take in a new event from the store. The priority is that of the chat with
-- the event. For invites, that's the chat with the friend.
recorded :: EventStore -> EventId -> Priority -> Time -> Alerts -> Alerts
recorded store i priority now a = case lookupEvent i store of
  Nothing -> a
  Just e  -> change e (if byUser (eventContent e) then used (eventAuthor e) now a else a)
  where
    friendChat = friendGraph (alertsAccount a)
    change e = case eventContent e of
      Received {} -> add (eventGraph e) priority (alert Message)
      ReceivedPrivately {} -> add (eventGraph e) priority (alert Message)
      File _ _ _ _ True _ -> add (eventGraph e) priority (alert Message)
      CallStarted _ True _ -> add (eventGraph e) priority (alert Call)
      FriendRequest {} -> add (eventGraph e) Group (alert Request)
      ChatInvite from _ _ _
        | priority /= Muted -> add (friendChat from) Friend (alert Request)
      CallEnded call Nothing (Since False) -> missed call i (eventRank e)
      CallEnded call _ _ -> answered call
      AnswerInvite invite _ _ -> answered invite
      WantFriend friend _ _ -> friendAnswered store friend
      UnwantFriend friend -> silence (friendChat friend) . friendAnswered store friend
      ReadUpTo g _ rank -> readUpTo g rank now
      SettingContent (ConversationScope g) setting
        | Mute until' _ <- keptValue setting, maybe True (> eventTime e) until' -> silence g
      FactContent (ChatSubject c) (Joined False) -> silence (chatGraph c)
      Wish (ChatSubject c) (Joined False) -> silence (chatGraph c)
      PushEndpoint device url _ _ _
        | Text.null url -> remove device
        -- Devices only write this in a session.
        | otherwise -> register device True
      DeviceGone device -> \b -> remove device b { alertsUsed = Map.delete device (alertsUsed b) }
      _ -> id
      where alert kind = Alert i (eventGraph e) (eventRank e) kind now now False
    remove device b = b { alertsTargets = Map.delete device (alertsTargets b) }

-- | Note that a device sent a 'Read' message advancing read positions. This
-- clears alerts up to each rank and marks the device as recently used.
markedRead :: PublicKey -> [ReadMark] -> Time -> Alerts -> Alerts
markedRead _ [] _ alerts = alerts
markedRead device entries now alerts =
  used device now (foldr (\(ReadMark g rank _) -> readUpTo g rank now) alerts entries)

-- | Process a message from a device in a session. 'Heads' confirm these events
-- and all their ancestors. An equal digest in a 'Summary' confirms all events in
-- that graph.
received :: EventStore -> PublicKey -> SessionMessage -> Alerts -> Alerts
received store device message = onTarget device $ \t -> case message of
  Heads g heads  -> confirm g (\i -> reaches heads i store) t
  Summary theirs -> foldr (`confirm` const True) t
    [g | (g, digest) <- theirs, waitsFor g t, headsDigest (headsOf g store) == digest]
  _              -> t

-- | Note that the user answered or declined a call. Homes only write an event
-- about this when the call ends.
answered :: EventId -> Alerts -> Alerts
answered i = without ((== i) . alertEvent)

-- | Get the pushes to send now, at most one per device. Pass the answers to
-- 'sent'.
due :: Time -> Alerts -> ([Push], Alerts)
due now a = (catMaybes (Map.elems (fst <$> pushed)), a { alertsTargets = Map.map snd pushed })
  where pushed = Map.mapWithKey (push now) (alertsTargets a)

-- | Get the next time to call 'due'.
next :: Alerts -> Maybe Time
next = earliest . mapMaybe nextPush . Map.elems . alertsTargets

sent :: Push -> Outcome -> Time -> Alerts -> Alerts
sent p outcome now = onTarget (pushDevice p) $ \t -> case fst <$> targetSending t of
  Just current | current == p -> case outcome of
    Accepted    -> t
      { targetSending = Nothing
      , targetPaused = Just (after pause now)
      , targetRetry = Delay Nothing firstRetry
      , targetChats = Map.adjust (accepted now) (pushChat p) (targetChats t)
      }
    Gone        -> t { targetSending = Nothing, targetGone = True }
    Failed wait -> failed wait now t
  -- We gave up on this push.
  _ -> t

-- | Check whether the user caused this event. A device can write events like
-- 'FileAnswered' without the user.
byUser :: Content -> Bool
byUser = \case
  Send {}                 -> True
  SendPrivately {}        -> True
  File _ _ _ _ incoming _ -> not incoming
  WantFriend {}           -> True
  UnwantFriend _          -> True
  ReadUpTo {}             -> True
  MergeChat {}            -> True
  RelayBot {}             -> True
  Wish {}                 -> True
  AnswerInvite {}         -> True
  SettingContent {}       -> True
  ClearSetting {}         -> True
  NewChat {}              -> True
  JoinChat {}             -> True
  InviteToChat {}         -> True
  _                       -> False

-- Times

after :: Int64 -> Time -> Time
after ms = nearestTime . (+ ms) . timeMillis

earliest :: Ord a => [a] -> Maybe a
earliest [] = Nothing
earliest xs = Just (minimum xs)

start :: Time -> Int64 -> Delay -> Delay
start now longest d = Delay (Just (after (delayNext d) now)) (min longest (delayNext d * 2))

-- Chats

-- | Get the earliest time when we can push an event.
ready :: Chat -> Alert -> Time
ready c a = maybe id max (delayUntil (if alertKind a == Call then chatCalls c else chatMessages c)) (alertDue a)

-- | Get the sort key of a chat that we can push now. Calls come first. After
-- that, we choose the event with the longest wait.
order :: Time -> Chat -> Maybe (Bool, Time, Time)
order now c = earliest [(alertKind a /= Call, alertDue a, alertWritten a) | a <- chatAlerts c, ready c a <= now]

-- | Remove the pushed events after the push service accepts them.
accepted :: Time -> Chat -> Chat
accepted now c = c
  { chatAlerts = left
  , chatMessages = started (/= Call) (chatMessages c)
  , chatCalls = started (== Call) (chatCalls c)
  }
  where
    (pushed, left) = partition alertSending (chatAlerts c)
    started kind | any (kind . alertKind) pushed = start now (chatLongest c)
                 | otherwise = id

-- | Make all events of a chat wait until a time.
waitUntil :: Time -> Chat -> Chat
waitUntil t c = c { chatAlerts = [a { alertDue = max t (alertDue a) } | a <- chatAlerts c] }

dropping :: (Alert -> Bool) -> Chat -> Chat
dropping done c = c { chatAlerts = filter (not . done) (chatAlerts c) }

-- Devices

-- | Forget earlier failures. The endpoint may work again.
tryAgain :: Target -> Target
tryAgain t = t { targetGone = False, targetRetry = Delay Nothing firstRetry }

eachChat :: (Chat -> Chat) -> Target -> Target
eachChat f t = t { targetChats = Map.map f (targetChats t) }

-- | Someone looked at this chat.
seen :: GraphId -> Target -> Target
seen g t = t { targetChats = Map.update again g (targetChats t) }
  where
    again c | null (chatAlerts c) = Nothing
            | otherwise = Just c { chatMessages = Delay Nothing firstDelay, chatCalls = Delay Nothing firstDelay }

confirm :: GraphId -> (EventId -> Bool) -> Target -> Target
confirm g has = seen g . eachChat (dropping (\a -> alertGraph a == g && has (alertEvent a)))

-- | Check whether confirming a graph would change anything.
waitsFor :: GraphId -> Target -> Bool
waitsFor g t = Map.member g (targetChats t) || any (any ((== g) . alertGraph) . chatAlerts) (targetChats t)

-- | Get the time of the next push. During a push, this is the time when it
-- fails.
nextPush :: Target -> Maybe Time
nextPush t
  | Just (_, since) <- targetSending t = Just (after answerWithin since)
  | targetGone t = Nothing
  | otherwise = latest <$> earliest [ready c a | c <- Map.elems (targetChats t), a <- chatAlerts c]
  where latest time = maximum (time : catMaybes [targetPaused t, delayUntil (targetRetry t)])

push :: Time -> PublicKey -> Target -> (Maybe Push, Target)
push now device t0
  | Just time <- nextPush t, time <= now, (_, (g, c)) : _ <- sortOn fst chats =
      let p = Push device g (map alertEvent (chatAlerts c))
      in (Just p, t { targetSending = Just (p, now), targetChats = Map.insert g (sending c) (targetChats t) })
  | otherwise = (Nothing, t)
  where
    t1 | Just (_, since) <- targetSending t0, after answerWithin since <= now = failed Nothing now t0
       | otherwise = t0
    t = eachChat (dropping ((<= now) . after maxAge . alertWritten)) t1
    chats = [(o, chat) | chat@(_, c) <- Map.toList (targetChats t), Just o <- [order now c]]
    sending c = c { chatAlerts = [a { alertSending = True } | a <- chatAlerts c] }

failed :: Maybe Int64 -> Time -> Target -> Target
failed wait now t = t
  { targetSending = Nothing
  , targetPaused = Just (after pause now)
  , targetRetry = case wait of
      -- The time can be anything, but nothing waits longer than this.
      Just ms -> retry { delayUntil = Just (after (min maxAge ms) now) }
      Nothing -> retry
  }
  where retry = start now longestRetry (targetRetry t)

-- All devices

onTarget :: PublicKey -> (Target -> Target) -> Alerts -> Alerts
onTarget device f a = a { alertsTargets = Map.adjust f device (alertsTargets a) }

eachTarget :: (Target -> Target) -> Alerts -> Alerts
eachTarget f a = a { alertsTargets = Map.map f (alertsTargets a) }

add :: GraphId -> Priority -> Alert -> Alerts -> Alerts
add chat priority alert a = case priority of
  Muted  -> a
  Group  -> adding longestGroupDelay
  Friend -> adding longestFriendDelay
  where
    now = alertWritten alert
    active = Map.keys (Map.filter ((>= now) . after activeFor) (alertsUsed a))
    adding longest = a { alertsTargets = Map.mapWithKey (to longest) (alertsTargets a) }
    to longest device t = t { targetChats = Map.alter (Just . with . fromMaybe new) chat (targetChats t) }
      where
        new = Chat [] longest (Delay Nothing firstDelay) (Delay Nothing firstDelay)
        with c = c { chatAlerts = drop (length (chatAlerts c) + 1 - maxAlerts) (chatAlerts c) ++ [alert { alertDue = time }] }
        time | targetInSession t || any (/= device) active = after confirmWithin now
             | otherwise = now

without :: (Alert -> Bool) -> Alerts -> Alerts
without = eachTarget . eachChat . dropping

friendAnswered :: EventStore -> PublicKey -> Alerts -> Alerts
friendAnswered store friend = without $ \a -> alertKind a == Request && case eventContent <$> lookupEvent (alertEvent a) store of
  Just (FriendRequest from _) -> from == friend
  _                           -> False

-- | Turn a call into a missed call after the friend gives up. The 'CallEnded'
-- event replaces it.
missed :: EventId -> EventId -> Word64 -> Alerts -> Alerts
missed call ended rank = eachTarget . eachChat $ \c -> c { chatAlerts = map change (chatAlerts c) }
  where
    change a | alertEvent a == call = a { alertEvent = ended, alertRank = rank, alertKind = Message }
             | otherwise = a

readUpTo :: GraphId -> Word64 -> Time -> Alerts -> Alerts
readUpTo g rank now = eachTarget $ \t -> seen g t { targetChats = Map.adjust left g (targetChats t) }
  where
    -- The user is probably still reading.
    left = waitUntil (after confirmWithin now) . dropping (\a -> alertKind a /= Request && alertRank a <= rank)

-- | The user doesn't want to hear about this chat any more.
silence :: GraphId -> Alerts -> Alerts
silence chat = eachTarget $ \t -> t { targetChats = Map.delete chat (targetChats t) }
