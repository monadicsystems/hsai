{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

{- | Content blocks for the Messages API.

Anthropic represents message content as either a bare string or an array of
typed blocks discriminated on a @type@ field. This module models the response
blocks ('ContentBlock'), the request blocks ('ContentBlockParam'), and the
string-or-array wrapper ('Content') used for @messages[].content@ and @system@.

Field names are shared across many block variants (@cache_control@, @tool_use_id@,
…); 'DuplicateRecordFields' and 'NoFieldSelectors' keep them out of the module's
value namespace, and 'OverloadedRecordDot' / record patterns are used to read
them at the use site.
-}
module Anthropic.Message.Content (
    Content (..),
    ContentBlock (..),
    ContentBlockParam (..),
) where

import Anthropic.Message.Encoding (RawJSON, dropSuffix, taggedOptions, untaggedOptions)
import Anthropic.Message.Shared (CacheControlEphemeral)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Aeson qualified as Aeson
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import Data.Text (Text)
import Data.Vector (Vector)
import GHC.Generics (Generic)

-- | Message content: a bare string, or an array of request content blocks.
data Content
    = ContentText Text
    | ContentBlocks (Vector ContentBlockParam)
    deriving stock (Eq, Show, Generic)

instance ToJSON Content where
    toJSON = genericToJSON untaggedOptions
instance FromJSON Content where
    parseJSON = genericParseJSON untaggedOptions
instance ToSchema Content where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions untaggedOptions)

-- | A response content block (what the model returns).
data ContentBlock
    = TextBlock {text :: Text, citations :: Maybe RawJSON}
    | ThinkingBlock {thinking :: Text, signature :: Text}
    | RedactedThinkingBlock {data_ :: Text}
    | ToolUseBlock {id :: Text, name :: Text, input :: RawJSON}
    | ServerToolUseBlock {id :: Text, name :: Text, input :: RawJSON}
    deriving stock (Eq, Show, Generic)

-- | @TextBlock -> "text"@, @ServerToolUseBlock -> "server_tool_use"@, …
contentBlockOptions :: Aeson.Options
contentBlockOptions = taggedOptions (Aeson.camelTo2 '_' . dropSuffix "Block")

instance ToJSON ContentBlock where
    toJSON = genericToJSON contentBlockOptions
instance FromJSON ContentBlock where
    parseJSON = genericParseJSON contentBlockOptions
instance ToSchema ContentBlock where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions contentBlockOptions)

{- | A request content block (what you send). The full Anthropic taxonomy of
block types; the tool-result variants carry their payload as opaque 'RawJSON'.
-}
data ContentBlockParam
    = TextBlockParam {text :: Text, cacheControl :: Maybe CacheControlEphemeral}
    | ImageBlockParam {source :: RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | DocumentBlockParam {source :: RawJSON, title :: Maybe Text, cacheControl :: Maybe CacheControlEphemeral}
    | SearchResultBlockParam
        { source :: RawJSON
        , title :: Maybe Text
        , content :: Maybe RawJSON
        , cacheControl :: Maybe CacheControlEphemeral
        }
    | ThinkingBlockParam {thinking :: Text, signature :: Text}
    | RedactedThinkingBlockParam {data_ :: Text}
    | ToolUseBlockParam {id :: Text, name :: Text, input :: RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | ToolResultBlockParam
        { toolUseId :: Text
        , content :: Maybe RawJSON
        , isError :: Maybe Bool
        , cacheControl :: Maybe CacheControlEphemeral
        }
    | ServerToolUseBlockParam {id :: Text, name :: Text, input :: RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | WebSearchToolResultBlockParam {toolUseId :: Text, content :: Maybe RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | WebFetchToolResultBlockParam {toolUseId :: Text, content :: Maybe RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | CodeExecutionToolResultBlockParam {toolUseId :: Text, content :: Maybe RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | BashCodeExecutionToolResultBlockParam {toolUseId :: Text, content :: Maybe RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | TextEditorCodeExecutionToolResultBlockParam {toolUseId :: Text, content :: Maybe RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | ToolSearchToolResultBlockParam {toolUseId :: Text, content :: Maybe RawJSON, cacheControl :: Maybe CacheControlEphemeral}
    | ContainerUploadBlockParam {fileId :: Text, cacheControl :: Maybe CacheControlEphemeral}
    | MidConversationSystemBlockParam {content :: Maybe RawJSON}
    deriving stock (Eq, Show, Generic)

-- | @TextBlockParam -> "text"@, @WebSearchToolResultBlockParam -> "web_search_tool_result"@, …
contentBlockParamOptions :: Aeson.Options
contentBlockParamOptions = taggedOptions (Aeson.camelTo2 '_' . dropSuffix "BlockParam")

instance ToJSON ContentBlockParam where
    toJSON = genericToJSON contentBlockParamOptions
instance FromJSON ContentBlockParam where
    parseJSON = genericParseJSON contentBlockParamOptions
instance ToSchema ContentBlockParam where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions contentBlockParamOptions)
