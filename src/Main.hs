{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as C8
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.OpenApi (ToSchema)
import Data.Text (Text, pack)
import Data.Text.IO qualified as TIO
import GHC.Generics (Generic)
import Message
import Network.HTTP.Client qualified as HC
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types qualified as HTTP
import Okapi
import Okapi.HTTP.Headers (MediaType (..))
import Okapi.HTTP.Request.Body (json)
import Okapi.Record.Data qualified as Data
import Okapi.Record.Tree (Request (..))
import System.Environment
import System.IO (BufferMode (NoBuffering), hSetBuffering, stdout)

data MessageParams = MessageParams
    { model :: Text
    , messages :: [MessageParam]
    , max_tokens :: Integer
    }
    deriving (Generic, Aeson.FromJSON, Aeson.ToJSON, ToSchema)

data MessageParam = MessageParam
    { content :: Text
    , role :: Text
    }
    deriving (Generic, Aeson.FromJSON, Aeson.ToJSON, ToSchema)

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

lookAtResult :: Either ClientError (CreateMessageResponses Data.Response) -> IO LBS8.ByteString
lookAtResult cmr = case cmr of
    Left _ -> error "errored"
    Right aResp -> case aResp of
        Created _ -> undefined
        Any resData -> do
            resData.body

createMessage (c, k) msg = do
    case c (createMessageEndpoint k) of
        Fn f -> f (Data.Request POST () [] Nothing (pure msg)) >>= lookAtResult

newClient = do
    menv <- lookupEnv "ANTHROPIC_API_KEY"
    case menv of
        Nothing -> error "missing ANTHROPIC_API_KEY"
        Just k -> do
            mgr <- HC.newManager tlsManagerSettings
            let settings = ClientSettings mgr "https://api.anthropic.com"
            pure (clientFor settings, C8.pack k)

main :: IO ()
main = do
    hSetBuffering stdout NoBuffering
    c <- newClient
    let history = []
        loop h = do
            putStr "you> "
            l <- pack <$> getLine
            res <- Aeson.decode @Message <$> createMessage c MessageParams{model = "claude-opus-4-6", messages = history ++ [MessageParam l "user"], max_tokens = 1024}
            case res of
                Nothing -> putStr "parsing failed" >> loop h
                Just (Message _ _ ((ContentBlock _ t) : _) _ r _ _ _ _ _) -> do
                    TIO.putStr $ "chat> " <> t <> "\n"
                    let h' = h ++ [MessageParam t r]
                    loop h'
    loop history
