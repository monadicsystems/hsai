{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Anthropic where

import Anthropic.Client
import Anthropic.Error
import Anthropic.Message
import Anthropic.Message.Content
import Anthropic.Message.MessageParam
import Data.Aeson qualified as A
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text, unpack)
import Data.Vector (fromList)
import GHC.Generics (Generic)
import Network.HTTP.Types qualified as HTTP
import Okapi
import Okapi.HTTP.Headers (MediaType (..))
import Okapi.HTTP.Request.Body (json)
import Okapi.Record.Data qualified as Data
import Okapi.Record.Tree (Request (..))

chat :: AnthropicClient -> MessageParams -> IO (Either AIError Message)
chat c params =
    case clientFor settings endpoint of
        Fn f -> do
            result <- f (Data.Request POST () [] Nothing (pure params))
            interpretResult result
  where
    settings = ClientSettings (anthropicManager c) (unpack (url c))
    endpoint = createMessageEndpoint (apiKey c)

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

interpretResult :: Either ClientError (CreateMessageResponses Data.Response) -> IO (Either AIError Message)
interpretResult cmr = case cmr of
    Left r -> pure $ Left (ClientSide r)
    Right aResp -> case aResp of
        Created _ -> undefined
        Any resData -> do
            b <- resData.body
            let mmsg = A.decode @Message b
            case mmsg of
                Nothing -> pure $ Left (DecodingFailed b)
                Just m -> pure (Right m)

createMessageReq key =
    requestPOST
        { path = do
            segment_ text "v1"
            segment_ text "messages"
            pure ()
        , headers = do
            contentType JSON
            field_ "X-Api-Key" key
            field_ "anthropic-version" "2023-06-01"
            maybeUserProfileId <- field' "anthropic-user-profile-id" text
            pure maybeUserProfileId
        , body = json @MessageParams
        }

data CreateMessageResponses f
    = Created (f (KnownStatus 201) HTTP.ResponseHeaders (IO LBS.ByteString))
    | Any (f HTTP.Status HTTP.ResponseHeaders (IO LBS.ByteString))
    deriving (Generic, Cases)

createMessageRes = response201

createMessageEndpoint k =
    createMessageReq k
        :-< cases @CreateMessageResponses
            response201
            response
