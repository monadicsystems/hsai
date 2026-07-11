{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

{- | The response side of the Messages API: the @Message@ object returned by
@POST /v1/messages@ and its constituent types.
-}
module Anthropic.Message (
    Message (..),
    Container (..),
    StopReason (..),
    RefusalStopDetails (..),
    Category (..),
    Usage (..),
    CacheCreation (..),
    ServerToolUsage (..),
    OutputTokensDetails (..),
    ServiceTier (..),

    -- * Re-exports
    ContentBlock (..),
    Role (..),
    Model (..),
) where

import Anthropic.Message.Content (ContentBlock (..))
import Anthropic.Message.Encoding (anthropicOptions, enumOptions, passthroughOptions)
import Anthropic.Message.Model (Model (..))
import Anthropic.Message.Shared (Role (..))
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import Data.Text (Text)
import Data.Vector (Vector)
import GHC.Generics (Generic)

-- | A response from @POST /v1/messages@.
data Message = Message
    { id :: Text
    , type_ :: Text
    , role :: Role
    , content :: Vector ContentBlock
    , model :: Model
    , stopReason :: Maybe StopReason
    , stopSequence :: Maybe Text
    , stopDetails :: Maybe RefusalStopDetails
    , container :: Maybe Container
    , usage :: Usage
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON Message where
    toJSON = genericToJSON anthropicOptions
instance FromJSON Message where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema Message where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | The code-execution container a response ran in, when one was used.
data Container = Container
    { id :: Text
    , expiresAt :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON Container where
    toJSON = genericToJSON anthropicOptions
instance FromJSON Container where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema Container where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | Why the model stopped generating.
data StopReason
    = EndTurn
    | MaxTokens
    | StopSequence
    | ToolUse
    | PauseTurn
    | Refusal
    deriving stock (Eq, Show, Generic)

instance ToJSON StopReason where
    toJSON = genericToJSON enumOptions
instance FromJSON StopReason where
    parseJSON = genericParseJSON enumOptions
instance ToSchema StopReason where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions enumOptions)

-- | Populated only when @stop_reason@ is @refusal@.
data RefusalStopDetails = RefusalStopDetails
    { type_ :: Text
    , category :: Maybe Category
    , explanation :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON RefusalStopDetails where
    toJSON = genericToJSON anthropicOptions
instance FromJSON RefusalStopDetails where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema RefusalStopDetails where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | The safety category behind a refusal.
data Category = Cyber | Bio | ReasoningExtraction | FrontierLlm
    deriving stock (Eq, Show, Generic)

instance ToJSON Category where
    toJSON = genericToJSON enumOptions
instance FromJSON Category where
    parseJSON = genericParseJSON enumOptions
instance ToSchema Category where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions enumOptions)

-- | Token usage for the request.
data Usage = Usage
    { inputTokens :: Integer
    , outputTokens :: Integer
    , cacheCreationInputTokens :: Maybe Integer
    , cacheReadInputTokens :: Maybe Integer
    , cacheCreation :: Maybe CacheCreation
    , serverToolUse :: Maybe ServerToolUsage
    , outputTokensDetails :: Maybe OutputTokensDetails
    , serviceTier :: Maybe ServiceTier
    , inferenceGeo :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON Usage where
    toJSON = genericToJSON anthropicOptions
instance FromJSON Usage where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema Usage where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

{- | Breakdown of tokens written to the prompt cache, by TTL. The @5m@/@1h@ keys
can't be produced by 'camelTo2', so the fields are spelled as the wire keys.
-}
data CacheCreation = CacheCreation
    { ephemeral_5m_input_tokens :: Maybe Integer
    , ephemeral_1h_input_tokens :: Maybe Integer
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON CacheCreation where
    toJSON = genericToJSON passthroughOptions
instance FromJSON CacheCreation where
    parseJSON = genericParseJSON passthroughOptions
instance ToSchema CacheCreation where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions passthroughOptions)

-- | Server-side tool invocation counts.
data ServerToolUsage = ServerToolUsage
    { webSearchRequests :: Maybe Integer
    , webFetchRequests :: Maybe Integer
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON ServerToolUsage where
    toJSON = genericToJSON anthropicOptions
instance FromJSON ServerToolUsage where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema ServerToolUsage where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | Optional per-response output-token breakdown.
data OutputTokensDetails = OutputTokensDetails
    { thinkingTokens :: Maybe Integer
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON OutputTokensDetails where
    toJSON = genericToJSON anthropicOptions
instance FromJSON OutputTokensDetails where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema OutputTokensDetails where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | Response-side @service_tier@ that actually served the request.
data ServiceTier = Standard | Priority | Batch
    deriving stock (Eq, Show, Generic)

instance ToJSON ServiceTier where
    toJSON = genericToJSON enumOptions
instance FromJSON ServiceTier where
    parseJSON = genericParseJSON enumOptions
instance ToSchema ServiceTier where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions enumOptions)
