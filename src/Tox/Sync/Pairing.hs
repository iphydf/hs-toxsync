{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Device pairing protocol. The home displays a link containing a one-time
-- code, and the new device sends that code in its friend request message.
module Tox.Sync.Pairing
  ( PairingLink (..)
  , parseLink
  , requestMessage
  ) where

import           Data.Bits              (xor)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import           Data.Char              (isHexDigit)
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text

-- | Parsed @tox:<address>?pair=<code>@ pairing URI (both fields hex-encoded).
data PairingLink = PairingLink
  { linkAddress :: Text
  , linkCode    :: Text
  } deriving (Eq, Show)

-- | Parse a pairing link consisting of a 38-byte Tox address (with a valid
-- checksum) and a 16-byte pairing code.
parseLink :: Text -> Maybe PairingLink
parseLink link = do
  rest <- Text.stripPrefix "tox:" (Text.strip link)
  let (address, query) = Text.breakOn "?pair=" rest
  code <- Text.stripPrefix "?pair=" query
  if hex 76 address && hex 32 code && checksummed address
    then Just (PairingLink (Text.toUpper address) (Text.toLower code))
    else Nothing
  where hex n t = Text.length t == n && Text.all isHexDigit t

-- | Verify the 2-byte Tox address checksum (XOR of the first 36 bytes in
-- 2-byte pairs).
checksummed :: Text -> Bool
checksummed address = case Base16.decode (Text.encodeUtf8 address) of
  Right bytes | BS.length bytes == 38 ->
    let (body, sums) = BS.splitAt 36 bytes
        pairs = [(BS.index body i, BS.index body (i + 1)) | i <- [0, 2 .. 34]]
        (a, b) = foldl (\(x, y) (p, q) -> (x `xor` p, y `xor` q)) (0, 0) pairs
    in BS.pack [a, b] == sums
  _ -> False

requestMessage :: PairingLink -> Text
requestMessage link = "pair:" <> linkCode link
