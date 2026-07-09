{-# LANGUAGE OverloadedStrings #-}

module Anthropic.Types
    ( Role (..)
    , Effort (..)
    , ServiceTier (..)
    , Display (..)
    , CacheControlEphemeral (..)
    , ephemeral
    , Metadata (..)
    , OutputConfig (..)
    , JsonOutputFormat (..)
    , Usage (..)
    , ThinkingConfig (..)
    ) where

import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.Maybe (catMaybes)
import Data.Text (Text)

-- | Conversation roles. Encoded as the wire strings the API expects.
data Role = User | Assistant | System
    deriving (Eq, Show)

instance ToJSON Role where
    toJSON User = "user"
    toJSON Assistant = "assistant"
    toJSON System = "system"

instance FromJSON Role where
    parseJSON = withText "Role" $ \t -> case t of
        "user" -> pure User
        "assistant" -> pure Assistant
        "system" -> pure System
        _ -> fail ("unknown role: " <> show t)

-- | Effort level (lives inside 'OutputConfig').
data Effort = Low | Medium | High | XHigh | Max
    deriving (Eq, Show)

effortText :: Effort -> Text
effortText Low = "low"
effortText Medium = "medium"
effortText High = "high"
effortText XHigh = "xhigh"
effortText Max = "max"

instance ToJSON Effort where
    toJSON = String . effortText

instance FromJSON Effort where
    parseJSON = withText "Effort" $ \t -> case t of
        "low" -> pure Low
        "medium" -> pure Medium
        "high" -> pure High
        "xhigh" -> pure XHigh
        "max" -> pure Max
        _ -> fail ("unknown effort: " <> show t)

data ServiceTier = ServiceTierAuto | ServiceTierStandardOnly
    deriving (Eq, Show)

instance ToJSON ServiceTier where
    toJSON ServiceTierAuto = "auto"
    toJSON ServiceTierStandardOnly = "standard_only"

instance FromJSON ServiceTier where
    parseJSON = withText "ServiceTier" $ \t -> case t of
        "auto" -> pure ServiceTierAuto
        "standard_only" -> pure ServiceTierStandardOnly
        _ -> fail ("unknown service tier: " <> show t)

-- | Whether thinking summaries are returned in the response.
data Display = Summarized | Omitted
    deriving (Eq, Show)

instance ToJSON Display where
    toJSON Summarized = "summarized"
    toJSON Omitted = "omitted"

instance FromJSON Display where
    parseJSON = withText "Display" $ \t -> case t of
        "summarized" -> pure Summarized
        "omitted" -> pure Omitted
        _ -> fail ("unknown display: " <> show t)

-- | @cache_control@ block. The @type@ is always @"ephemeral"@.
newtype CacheControlEphemeral = CacheControlEphemeral
    { cceTtl :: Maybe Text
    }
    deriving (Eq, Show)

-- | Convenience: an ephemeral cache-control block with the default TTL.
ephemeral :: CacheControlEphemeral
ephemeral = CacheControlEphemeral Nothing

instance ToJSON CacheControlEphemeral where
    toJSON c =
        object $
            ("type" .= String "ephemeral")
                : catMaybes [("ttl" .=) <$> cceTtl c]

instance FromJSON CacheControlEphemeral where
    parseJSON = withObject "CacheControlEphemeral" $ \o ->
        CacheControlEphemeral <$> o .:? "ttl"

newtype Metadata = Metadata
    { userId :: Maybe Text
    }
    deriving (Eq, Show)

instance ToJSON Metadata where
    toJSON m = object $ catMaybes [("user_id" .=) <$> userId m]

instance FromJSON Metadata where
    parseJSON = withObject "Metadata" $ \o -> Metadata <$> o .:? "user_id"

data OutputConfig = OutputConfig
    { ocEffort :: Maybe Effort
    , ocFormat :: Maybe JsonOutputFormat
    }
    deriving (Show)

instance ToJSON OutputConfig where
    toJSON o =
        object $
            catMaybes
                [ ("effort" .=) <$> ocEffort o
                , ("format" .=) <$> ocFormat o
                ]

newtype JsonOutputFormat = JsonOutputFormat
    { jofSchema :: Value
    }
    deriving (Show)

instance ToJSON JsonOutputFormat where
    toJSON j = object ["type" .= String "json_schema", "schema" .= jofSchema j]

-- | Token usage returned on a response.
data Usage = Usage
    { usageInputTokens :: Integer
    , usageOutputTokens :: Integer
    , usageCacheCreationInputTokens :: Maybe Integer
    , usageCacheReadInputTokens :: Maybe Integer
    }
    deriving (Eq, Show)

instance FromJSON Usage where
    parseJSON = withObject "Usage" $ \o ->
        Usage
            <$> o .: "input_tokens"
            <*> o .: "output_tokens"
            <*> o .:? "cache_creation_input_tokens"
            <*> o .:? "cache_read_input_tokens"

-- | Thinking configuration. Prefer 'ThinkingAdaptive' on current models;
-- 'ThinkingEnabled' (a fixed @budget_tokens@) is only for older models and is
-- rejected with a 400 on Opus 4.7/4.8, Sonnet 5, and Fable 5.
data ThinkingConfig
    = ThinkingAdaptive (Maybe Display)
    | ThinkingEnabled Integer (Maybe Display)
    | ThinkingDisabled
    deriving (Show)

displayField :: Maybe Display -> [Pair]
displayField = maybe [] (\d -> ["display" .= d])

instance ToJSON ThinkingConfig where
    toJSON (ThinkingAdaptive md) =
        object (("type" .= String "adaptive") : displayField md)
    toJSON (ThinkingEnabled budget md) =
        object
            ( ["type" .= String "enabled", "budget_tokens" .= budget]
                <> displayField md
            )
    toJSON ThinkingDisabled =
        object ["type" .= String "disabled"]
