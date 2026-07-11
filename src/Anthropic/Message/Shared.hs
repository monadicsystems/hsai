{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Types shared by both the request and response sides of the Messages API.
module Anthropic.Message.Shared (
    Role (..),
    CacheControlEphemeral (..),
    TimeToLive (..),
    ephemeral,
) where

import Anthropic.Message.Encoding (anthropicOptions, enumOptions)
import Data.Aeson (FromJSON (..), Options (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | The author of a message.
data Role = User | Assistant
    deriving stock (Eq, Show, Generic)

instance ToJSON Role where
    toJSON = genericToJSON enumOptions
instance FromJSON Role where
    parseJSON = genericParseJSON enumOptions
instance ToSchema Role where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions enumOptions)

-- | Cache lifetime for a prompt-cache breakpoint.
data TimeToLive = FiveM | OneH
    deriving stock (Eq, Show, Generic)

{- | @FiveM@/@OneH@ serialize as Anthropic's @"5m"@/@"1h"@, which 'camelTo2'
can't produce, so this union gets its own tag modifier.
-}
timeToLiveOptions :: Options
timeToLiveOptions =
    enumOptions
        { constructorTagModifier = \case
            "FiveM" -> "5m"
            "OneH" -> "1h"
            s -> s
        }

instance ToJSON TimeToLive where
    toJSON = genericToJSON timeToLiveOptions
instance FromJSON TimeToLive where
    parseJSON = genericParseJSON timeToLiveOptions
instance ToSchema TimeToLive where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions timeToLiveOptions)

-- | @cache_control@ marker placed on a content block, tool, or system prompt.
data CacheControlEphemeral = CacheControlEphemeral
    { type_ :: Text
    , ttl :: Maybe TimeToLive
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON CacheControlEphemeral where
    toJSON = genericToJSON anthropicOptions
instance FromJSON CacheControlEphemeral where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema CacheControlEphemeral where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | @{"type": "ephemeral"}@ with the default (5-minute) TTL.
ephemeral :: CacheControlEphemeral
ephemeral = CacheControlEphemeral{type_ = "ephemeral", ttl = Nothing}
