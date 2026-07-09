{-# LANGUAGE OverloadedStrings #-}

module Anthropic.Messages
    ( -- * Request (POST /v1/messages body)
      CreateMessageRequest (..)
    , defaultCreateMessageRequest
    , MessageParam (..)
    , Content (..)
    , ContentBlockParam (..)
    , TextBlockParam (..)
    , SystemPrompt (..)

      -- * Response (the Message object the API returns)
    , MessageResponse (..)
    , ContentBlock (..)

      -- * Helpers
    , userText
    , assistantText
    ) where

import Anthropic.Tools
import Anthropic.Types
import Data.Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Vector (Vector)
import qualified Data.Vector as V

-- ---------------------------------------------------------------------------
-- Request
-- ---------------------------------------------------------------------------

data CreateMessageRequest = CreateMessageRequest
    { cmrModel :: Text
    , cmrMaxTokens :: Integer
    , cmrMessages :: Vector MessageParam
    , cmrSystem :: Maybe SystemPrompt
    , cmrMetadata :: Maybe Metadata
    , cmrOutputConfig :: Maybe OutputConfig
    , cmrServiceTier :: Maybe ServiceTier
    , cmrStopSequences :: Vector Text
    , cmrStream :: Maybe Bool
    , cmrThinking :: Maybe ThinkingConfig
    , cmrToolChoice :: Maybe ToolChoice
    , cmrTools :: Maybe (Vector ToolUnion)
    , cmrContainer :: Maybe Text
    , cmrCacheControl :: Maybe CacheControlEphemeral
    }

-- | A request with only the required fields set; everything else defaults to
-- absent. Build with record-update syntax to add options.
defaultCreateMessageRequest ::
    Text -> Integer -> Vector MessageParam -> CreateMessageRequest
defaultCreateMessageRequest model maxTokens msgs =
    CreateMessageRequest
        { cmrModel = model
        , cmrMaxTokens = maxTokens
        , cmrMessages = msgs
        , cmrSystem = Nothing
        , cmrMetadata = Nothing
        , cmrOutputConfig = Nothing
        , cmrServiceTier = Nothing
        , cmrStopSequences = V.empty
        , cmrStream = Nothing
        , cmrThinking = Nothing
        , cmrToolChoice = Nothing
        , cmrTools = Nothing
        , cmrContainer = Nothing
        , cmrCacheControl = Nothing
        }

instance ToJSON CreateMessageRequest where
    toJSON r =
        object $
            [ "model" .= cmrModel r
            , "max_tokens" .= cmrMaxTokens r
            , "messages" .= cmrMessages r
            ]
                <> catMaybes
                    [ ("system" .=) <$> cmrSystem r
                    , ("metadata" .=) <$> cmrMetadata r
                    , ("output_config" .=) <$> cmrOutputConfig r
                    , ("service_tier" .=) <$> cmrServiceTier r
                    , ("stream" .=) <$> cmrStream r
                    , ("thinking" .=) <$> cmrThinking r
                    , ("tool_choice" .=) <$> cmrToolChoice r
                    , ("tools" .=) <$> cmrTools r
                    , ("container" .=) <$> cmrContainer r
                    , ("cache_control" .=) <$> cmrCacheControl r
                    ]
                <> ["stop_sequences" .= cmrStopSequences r | not (V.null (cmrStopSequences r))]

data MessageParam = MessageParam
    { mpRole :: Role
    , mpContent :: Content
    }

instance ToJSON MessageParam where
    toJSON m = object ["role" .= mpRole m, "content" .= mpContent m]

-- | A message's content: either a plain string or a list of blocks.
data Content
    = ContentText Text
    | ContentBlocks (Vector ContentBlockParam)

instance ToJSON Content where
    toJSON (ContentText t) = String t
    toJSON (ContentBlocks bs) = toJSON bs

-- | Content blocks sent in a request.
data ContentBlockParam
    = -- | text, optional cache_control
      CBPText Text (Maybe CacheControlEphemeral)
    | -- | media_type, base64 data
      CBPImageBase64 Text Text
    | -- | url
      CBPImageUrl Text
    | -- | id, name, input
      CBPToolUse Text Text Value
    | -- | tool_use_id, content, is_error
      CBPToolResult Text Text Bool

instance ToJSON ContentBlockParam where
    toJSON (CBPText t cc) =
        object $
            ["type" .= String "text", "text" .= t]
                <> catMaybes [("cache_control" .=) <$> cc]
    toJSON (CBPImageBase64 mt d) =
        object
            [ "type" .= String "image"
            , "source" .= object ["type" .= String "base64", "media_type" .= mt, "data" .= d]
            ]
    toJSON (CBPImageUrl u) =
        object
            [ "type" .= String "image"
            , "source" .= object ["type" .= String "url", "url" .= u]
            ]
    toJSON (CBPToolUse i n inp) =
        object ["type" .= String "tool_use", "id" .= i, "name" .= n, "input" .= inp]
    toJSON (CBPToolResult tid c isErr) =
        object
            [ "type" .= String "tool_result"
            , "tool_use_id" .= tid
            , "content" .= c
            , "is_error" .= isErr
            ]

data TextBlockParam = TextBlockParam
    { tbpText :: Text
    , tbpCacheControl :: Maybe CacheControlEphemeral
    }

instance ToJSON TextBlockParam where
    toJSON t =
        object $
            ["type" .= String "text", "text" .= tbpText t]
                <> catMaybes [("cache_control" .=) <$> tbpCacheControl t]

-- | The @system@ field: a plain string or a list of text blocks.
data SystemPrompt
    = SystemText Text
    | SystemBlocks (Vector TextBlockParam)

instance ToJSON SystemPrompt where
    toJSON (SystemText t) = String t
    toJSON (SystemBlocks bs) = toJSON bs

-- ---------------------------------------------------------------------------
-- Response
-- ---------------------------------------------------------------------------

data MessageResponse = MessageResponse
    { mrId :: Text
    , mrRole :: Role
    , mrModel :: Text
    , mrContent :: Vector ContentBlock
    , mrStopReason :: Maybe Text
    , mrStopSequence :: Maybe Text
    , mrUsage :: Usage
    }
    deriving (Show)

instance FromJSON MessageResponse where
    parseJSON = withObject "MessageResponse" $ \o ->
        MessageResponse
            <$> o .: "id"
            <*> o .: "role"
            <*> o .: "model"
            <*> o .: "content"
            <*> o .:? "stop_reason"
            <*> o .:? "stop_sequence"
            <*> o .: "usage"

-- | Content blocks in a response. Unknown block types are preserved as raw
-- JSON in 'CBOther' rather than failing the whole decode.
data ContentBlock
    = CBText Text
    | CBThinking Text
    | CBToolUse Text Text Value
    | CBOther Value
    deriving (Show)

instance FromJSON ContentBlock where
    parseJSON = withObject "ContentBlock" $ \o -> do
        ty <- o .: "type"
        case (ty :: Text) of
            "text" -> CBText <$> o .: "text"
            "thinking" -> CBThinking <$> o .: "thinking"
            "tool_use" -> CBToolUse <$> o .: "id" <*> o .: "name" <*> o .: "input"
            _ -> pure (CBOther (Object o))

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

userText :: Text -> MessageParam
userText t = MessageParam User (ContentText t)

assistantText :: Text -> MessageParam
assistantText t = MessageParam Assistant (ContentText t)
