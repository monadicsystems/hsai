{-# LANGUAGE DerivingStrategies #-}

{- | The events Anthropic sends on the streaming endpoint.

Each SSE frame carries its payload as JSON on a @data:@ line, and that JSON is
self-describing: its @type@ field repeats the name on the frame's @event:@ line.
So the @event:@ line is redundant and we decode the payload alone.

The constructors are positional rather than records because @content_block_delta@
and @message_delta@ both use the key @delta@ for objects of different shapes,
which a single record field cannot express. That rules out generic deriving, so
'FromJSON' is written by hand.
-}
module Anthropic.Stream.StreamEvent (
    StreamEvent (..),
) where

import Anthropic.Error (AnthropicAPIErrorBody)
import Anthropic.Message (ContentBlock, Message)
import Anthropic.Stream.Delta (Delta, DeltaUsage, MessageDeltaBody)
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Text (Text, unpack)
import GHC.Generics (Generic)

data StreamEvent
    = MessageStart Message
    | ContentBlockStart Integer ContentBlock
    | ContentBlockDelta Integer Delta
    | ContentBlockStop Integer
    | MessageDelta MessageDeltaBody DeltaUsage
    | MessageStop
    | Ping
    | StreamError AnthropicAPIErrorBody
    deriving stock (Eq, Show, Generic)

instance FromJSON StreamEvent where
    parseJSON = withObject "StreamEvent" $ \o -> do
        t <- o .: "type"
        case t :: Text of
            "message_start" -> MessageStart <$> o .: "message"
            "content_block_start" -> ContentBlockStart <$> o .: "index" <*> o .: "content_block"
            "content_block_delta" -> ContentBlockDelta <$> o .: "index" <*> o .: "delta"
            "content_block_stop" -> ContentBlockStop <$> o .: "index"
            "message_delta" -> MessageDelta <$> o .: "delta" <*> o .: "usage"
            "message_stop" -> pure MessageStop
            "ping" -> pure Ping
            "error" -> StreamError <$> o .: "error"
            _ -> fail ("unknown stream event type: " <> unpack t)
