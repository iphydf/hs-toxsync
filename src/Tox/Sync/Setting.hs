{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
-- | Account and conversation settings shared across all devices of an account.
module Tox.Sync.Setting
  ( Scope (..)
  , Setting (..)
  , Pictures (..)
  , PictureEncoding (..)
  , Time
  , time
  , nearestTime
  , timeMillis
  , maxTime
  , Kept (..)
  , kept
  , settingKind
  , maxSetting
  , withSetting
  ) where

import           Data.Int          (Int64)
import           Data.Schema.Codec (HasCodec (..), Kept (..), Lenience (..),
                                    SumOptions (..), Unrecognised (..),
                                    defaultSumOptions, genericCodecWith, kept,
                                    keptWith, refine)
import           Data.Word         (Word64)
import           GHC.Generics      (Generic)

import           Tox.Sync.Id

data Scope
  = AccountScope
  | ConversationScope GraphId
  | UnknownScope Unrecognised
    -- ^ Scope from a newer protocol version. We just ignore it locally.
  deriving (Eq, Ord, Show, Generic)

instance HasCodec Scope

data PictureEncoding = Original | Qoi
  deriving (Eq, Show, Enum, Bounded, Generic)

instance HasCodec PictureEncoding

-- | Preferred encoding for outgoing pictures.
data Pictures = Pictures PictureEncoding
  deriving (Eq, Show, Generic)

instance HasCodec Pictures

-- | Each setting variant carries an extensible record so newer versions can
-- append fields.
data Setting
  = Mute (Maybe Time) Bool
    -- ^ Suppress notifications until the given timestamp (or indefinitely if
    -- 'Nothing'). If the flag is 'True', mentions still notify.
  | PictureFormat Pictures
  | UnknownSetting Unrecognised
    -- ^ Unknown or undecodable setting. We just keep and forward it without
    -- applying it.
  deriving (Eq, Show, Generic)

instance HasCodec Setting where
  codec = genericCodecWith defaultSumOptions { sumLenience = AnyError }

-- | Timestamp in milliseconds since the Unix epoch (bounded by 'maxTime').
newtype Time = Time Int64
  deriving (Eq, Ord, Show)

time :: Int64 -> Maybe Time
time ms
  | abs ms <= maxTime = Just (Time ms)
  | otherwise         = Nothing

-- | Clamp an arbitrary millisecond timestamp into the representable range.
nearestTime :: Int64 -> Time
nearestTime = Time . max (-maxTime) . min maxTime

timeMillis :: Time -> Int64
timeMillis (Time ms) = ms

instance HasCodec Time where
  codec = refine "Not a time" time timeMillis codec

settingKind :: Setting -> Word64
settingKind = \case
  Mute _ _ -> 0
  PictureFormat _ -> 1
  UnknownSetting (Unrecognised kind _) -> kind

-- | Maximum encoded size for a setting (every device stores all settings).
maxSetting :: Int
maxSetting = 1024

-- | Maximum timestamp offset from the Unix epoch in milliseconds (matching
-- ECMAScript and Dart 'DateTime' limits).
maxTime :: Int64
maxTime = 8640000000000000

-- | Update a 'Kept' setting while keeping any trailing unknown fields from
-- newer protocol versions.
withSetting :: Setting -> Kept Setting -> Kept Setting
withSetting = keptWith
