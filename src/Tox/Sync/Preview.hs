{-# LANGUAGE DeriveGeneric     #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Previews of messages in push notifications. A device asks for previews in
-- the 'Tox.Sync.Event.PushEndpoint' event.
module Tox.Sync.Preview
  ( Preview (..)
  , Line (..)
  , recordSize
  , previewRecord
  ) where

import           Data.Bits          ((.&.))
import qualified Data.ByteString    as BS
import           Data.Schema.Codec  (HasCodec, encode)
import           Data.Text          (Text)
import qualified Data.Text.Encoding as Text
import           Data.Word          (Word64)
import           GHC.Generics       (Generic)

import           Tox.Sync.Id
import           Tox.Sync.Setting   (Time)

-- | Length of the record that we encrypt. All previews have the same length to
-- hide how long the messages are.
recordSize :: Int
recordSize = 2048

-- | Delimiter after the data in the last record of a push (RFC 8188).
delimiter :: BS.ByteString
delimiter = "\2"

-- | Maximum length of a name in bytes. Tox has the same limit, but names that
-- aren't valid UTF-8 can get longer.
maxName :: Int
maxName = 128

-- | The new events of a chat.
data Preview = Preview
  { previewAccount :: PublicKey
  , previewGraph   :: GraphId
    -- ^ The account graph for friend requests.
  , previewEvent   :: EventId
    -- ^ The newest event.
  , previewChat    :: Text
    -- ^ Name of the friend or group. Empty for friend requests.
  , previewLines   :: [Line]
    -- ^ Sorted from oldest to newest.
  , previewUnread  :: Word64
    -- ^ Number of unread messages in the account, without those in muted chats.
  } deriving (Eq, Show, Generic)

instance HasCodec Preview

-- | An event in a 'Preview'.
data Line = Line
  { lineKind   :: Word64
    -- ^ Tag of the event content. For missed calls, this is the tag of
    -- 'Tox.Sync.Event.CallEnded'.
  , lineSender :: Text
    -- ^ Name of the sender. Empty for friends and for actions.
  , lineText   :: Text
    -- ^ Text of the message. For files and invites, this is the name.
  , lineTime   :: Time
  , lineVideo  :: Bool
    -- ^ True for calls with video.
  } deriving (Eq, Show, Generic)

instance HasCodec Line

-- | Get the record to encrypt: the preview, a delimiter and padding. If the
-- preview is too long, we leave out the oldest lines. If the newest line is too
-- long by itself, we cut its text.
previewRecord :: Preview -> BS.ByteString
previewRecord p = BS.take recordSize (encode (fitting named) <> delimiter <> BS.replicate recordSize 0)
  where
    named = p
      { previewChat = cut maxName (previewChat p)
      , previewLines = [line { lineSender = cut maxName (lineSender line) } | line <- previewLines p] }

fitting :: Preview -> Preview
fitting p
  | excess <= 0 = p
  | otherwise = case previewLines p of
      []       -> p
      [line]   -> p { previewLines = [line { lineText = cut (size line - excess) (lineText line) }] }
      _ : rest -> fitting p { previewLines = rest }
  where
    excess = BS.length (encode p <> delimiter) - recordSize
    size = BS.length . Text.encodeUtf8 . lineText

-- | Cut a text to at most this many bytes without splitting a character.
cut :: Int -> Text -> Text
cut size text
  | BS.length bytes <= size = text
  | otherwise = Text.decodeUtf8 (BS.take (until starts (subtract 1) size) bytes)
  where
    bytes = Text.encodeUtf8 text
    starts i = BS.index bytes i .&. 0xc0 /= 0x80
