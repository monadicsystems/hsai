{-# LANGUAGE DerivingStrategies #-}

-- | The incremental payloads carried by @content_block_delta@ and @message_delta@ events.
module Anthropic.Stream.Delta (
    Delta (..),
    MessageDeltaBody (..),
    DeltaUsage (..),
) where

import Anthropic.Encoding (anthropicOptions, taggedOptions)
import Anthropic.Message (StopReason)
import Data.Aeson (FromJSON (..), camelTo2, genericParseJSON)
import Data.Text (Text)
import GHC.Generics (Generic)

{- | The @delta@ of a @content_block_delta@ event. Tagged on @type@:
@TextDelta -> "text_delta"@, @InputJsonDelta -> "input_json_delta"@, …
-}
data Delta
    = TextDelta {text :: Text}
    | InputJsonDelta {partialJson :: Text}
    | ThinkingDelta {thinking :: Text}
    | SignatureDelta {signature :: Text}
    deriving stock (Eq, Show, Generic)

instance FromJSON Delta where
    parseJSON = genericParseJSON (taggedOptions (camelTo2 '_'))

{- | The @delta@ of a @message_delta@ event.

Despite the shared @delta@ key on the wire, this is /not/ a 'Delta': the object
carries no @type@ tag, so it is a plain record rather than a tagged union.
-}
data MessageDeltaBody = MessageDeltaBody
    { stopReason :: Maybe StopReason
    , stopSequence :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON MessageDeltaBody where
    parseJSON = genericParseJSON anthropicOptions

-- | The @usage@ of a @message_delta@ event, which carries only the output count.
newtype DeltaUsage = DeltaUsage {outputTokens :: Integer}
    deriving stock (Eq, Show, Generic)

instance FromJSON DeltaUsage where
    parseJSON = genericParseJSON anthropicOptions
