{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

{- | The request side of the Messages API: the @POST /v1/messages@ body
('MessageParams') and its constituent parameter types.
-}
module Anthropic.Message.MessageParam (
    -- * Request body
    MessageParams (..),
    MessageParam (..),
    messageParams,

    -- * Parameters
    Metadata (..),
    OutputConfig (..),
    Effort (..),
    JSONOutputFormat (..),
    ServiceTier (..),
    ThinkingConfigParam (..),
    ToolChoice (..),
    ToolUnion (..),

    -- * Re-exports
    Content (..),
    Role (..),
    CacheControlEphemeral (..),
    TimeToLive (..),
) where

import Anthropic.Message.Content (Content (..))
import Anthropic.Message.Encoding (RawJSON, anthropicOptions, dropPrefix, enumOptions, taggedOptions)
import Anthropic.Message.Model (Model)
import Anthropic.Message.Shared (CacheControlEphemeral (..), Role (..), TimeToLive (..))
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Aeson qualified as Aeson
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import Data.Text (Text)
import Data.Vector (Vector)
import GHC.Generics (Generic)

-- | A single message in the request.
data MessageParam = MessageParam
    { content :: Content
    , role :: Role
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON MessageParam where
    toJSON = genericToJSON anthropicOptions
instance FromJSON MessageParam where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema MessageParam where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

{- | The @POST /v1/messages@ request body. Only @model@, @messages@, and
@max_tokens@ are required; the rest are optional and omitted when 'Nothing'.
-}
data MessageParams = MessageParams
    { maxTokens :: Integer
    , messages :: Vector MessageParam
    , model :: Model
    , cacheControl :: Maybe CacheControlEphemeral
    , container :: Maybe Text
    , inferenceGeo :: Maybe Text
    , metadata :: Maybe Metadata
    , outputConfig :: Maybe OutputConfig
    , serviceTier :: Maybe ServiceTier
    , stopSequences :: Maybe (Vector Text)
    , stream :: Maybe Bool
    , system :: Maybe Content
    , thinking :: Maybe ThinkingConfigParam
    , toolChoice :: Maybe ToolChoice
    , tools :: Maybe (Vector ToolUnion)
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON MessageParams where
    toJSON = genericToJSON anthropicOptions
instance FromJSON MessageParams where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema MessageParams where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | A minimal request: the three required fields, everything else defaulted.
messageParams :: Model -> Integer -> Vector MessageParam -> MessageParams
messageParams m mt msgs =
    MessageParams
        { model = m
        , maxTokens = mt
        , messages = msgs
        , cacheControl = Nothing
        , container = Nothing
        , inferenceGeo = Nothing
        , metadata = Nothing
        , outputConfig = Nothing
        , serviceTier = Nothing
        , stopSequences = Nothing
        , stream = Nothing
        , system = Nothing
        , thinking = Nothing
        , toolChoice = Nothing
        , tools = Nothing
        }

-- | Request metadata; @user_id@ associates the request with an end user.
newtype Metadata = Metadata {userId :: Maybe Text}
    deriving stock (Eq, Show, Generic)

instance ToJSON Metadata where
    toJSON = genericToJSON anthropicOptions
instance FromJSON Metadata where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema Metadata where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | Reasoning effort / structured-output configuration.
data OutputConfig = OutputConfig
    { effort :: Maybe Effort
    , format :: Maybe JSONOutputFormat
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON OutputConfig where
    toJSON = genericToJSON anthropicOptions
instance FromJSON OutputConfig where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema OutputConfig where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | How much thinking/overall spend to allow.
data Effort = Low | Medium | High | Xhigh | Max
    deriving stock (Eq, Show, Generic)

instance ToJSON Effort where
    toJSON = genericToJSON enumOptions
instance FromJSON Effort where
    parseJSON = genericParseJSON enumOptions
instance ToSchema Effort where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions enumOptions)

-- | Constrain the response to a JSON schema (@output_config.format@).
data JSONOutputFormat = JSONOutputFormat
    { type_ :: Text
    , schema :: RawJSON
    , name :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON JSONOutputFormat where
    toJSON = genericToJSON anthropicOptions
instance FromJSON JSONOutputFormat where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema JSONOutputFormat where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)

-- | Request-side @service_tier@ (distinct from the response's usage tier).
data ServiceTier = Auto | StandardOnly
    deriving stock (Eq, Show, Generic)

instance ToJSON ServiceTier where
    toJSON = genericToJSON enumOptions
instance FromJSON ServiceTier where
    parseJSON = genericParseJSON enumOptions
instance ToSchema ServiceTier where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions enumOptions)

-- | Extended-thinking configuration.
data ThinkingConfigParam
    = ThinkingConfigEnabled {budgetTokens :: Integer}
    | ThinkingConfigDisabled {}
    | ThinkingConfigAdaptive {display :: Maybe Text}
    deriving stock (Eq, Show, Generic)

thinkingConfigOptions :: Aeson.Options
thinkingConfigOptions = taggedOptions (Aeson.camelTo2 '_' . dropPrefix "ThinkingConfig")

instance ToJSON ThinkingConfigParam where
    toJSON = genericToJSON thinkingConfigOptions
instance FromJSON ThinkingConfigParam where
    parseJSON = genericParseJSON thinkingConfigOptions
instance ToSchema ThinkingConfigParam where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions thinkingConfigOptions)

-- | How the model should choose among the available tools.
data ToolChoice
    = ToolChoiceAuto {disableParallelToolUse :: Maybe Bool}
    | ToolChoiceAny {disableParallelToolUse :: Maybe Bool}
    | ToolChoiceTool {name :: Text, disableParallelToolUse :: Maybe Bool}
    | ToolChoiceNone {}
    deriving stock (Eq, Show, Generic)

toolChoiceOptions :: Aeson.Options
toolChoiceOptions = taggedOptions (Aeson.camelTo2 '_' . dropPrefix "ToolChoice")

instance ToJSON ToolChoice where
    toJSON = genericToJSON toolChoiceOptions
instance FromJSON ToolChoice where
    parseJSON = genericParseJSON toolChoiceOptions
instance ToSchema ToolChoice where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions toolChoiceOptions)

{- | A tool the model may call. Currently the client-defined custom tool; the
server-hosted tool variants (web search, code execution, …) are future work.
-}
data ToolUnion = Tool
    { name :: Text
    , description :: Maybe Text
    , inputSchema :: RawJSON
    , cacheControl :: Maybe CacheControlEphemeral
    }
    deriving stock (Eq, Show, Generic)

instance ToJSON ToolUnion where
    toJSON = genericToJSON anthropicOptions
instance FromJSON ToolUnion where
    parseJSON = genericParseJSON anthropicOptions
instance ToSchema ToolUnion where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions anthropicOptions)
