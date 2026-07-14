module Anthropic where

import Anthropic.Client
import Anthropic.Error
import Anthropic.Message
import Anthropic.Message.Content
import Anthropic.Message.MessageParam
import Anthropic.Stream
import Anthropic.Stream.Delta
import Anthropic.Stream.StreamEvent
import Control.Exception (try)
import Data.Aeson (eitherDecode)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Data.Vector (fromList)
import Network.HTTP.Client
import Network.HTTP.Types.Status

chat :: AnthropicClient -> MessageParams -> IO (Either AIError Message)
chat c params@MessageParams{stream} =
    case stream of
        Just True -> streamChat c params render
        _ -> do
            req <- messageRequest c params
            mres <- try @HttpException (httpLbs req (anthropicManager c))
            case mres of
                Left err -> pure $ Left (GeneralError (show err))
                Right res ->
                    case statusCode (responseStatus res) of
                        200 ->
                            case eitherDecode @Message (responseBody res) of
                                Left err -> pure $ Left (GeneralError err)
                                Right msg -> pure $ Right msg
                        s -> pure $ Left (HttpError s (responseBody res))
  where
    render :: StreamEvent -> IO ()
    render (ContentBlockDelta _ (TextDelta t)) = TIO.putStr t
    render _ = pure ()

user :: Text -> MessageParam
user t = MessageParam{role = User, content = ContentText t}

assistant :: Text -> MessageParam
assistant t = MessageParam{role = Assistant, content = ContentText t}

textBlock :: Text -> ContentBlockParam
textBlock t = TextBlockParam t Nothing

block :: Role -> [ContentBlockParam] -> MessageParam
block r blks = MessageParam{role = r, content = ContentBlocks (fromList blks)}

messageParams :: Text -> Integer -> [MessageParam] -> MessageParams
messageParams m t b =
    MessageParams
        { model = Model m
        , maxTokens = t
        , messages = fromList b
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
