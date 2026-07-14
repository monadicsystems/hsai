{-# LANGUAGE DeriveAnyClass #-}

module Anthropic.Client where

import Anthropic.Error
import Anthropic.Message.MessageParam (MessageParams)
import Control.Exception (throwIO)
import Data.Aeson qualified as A
import Data.ByteString (ByteString)
import Data.Text (Text, pack, unpack)
import Data.Text.Encoding (encodeUtf8)
import DotEnv.Micro (loadDotEnv)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import System.Directory
import System.Environment
import Prelude hiding (readFile)

data ApiKeySource
    = FromEnv
    | FromLiteral Text
    | FromFile FilePath

anthropicSettings :: Settings
anthropicSettings = Settings FromEnv "https://api.anthropic.com/v1"

withKey :: Text -> Settings -> Settings
withKey k s = s{apiKeySource = FromLiteral k}

withKeyFilePath :: FilePath -> Settings -> Settings
withKeyFilePath fp s = s{apiKeySource = FromFile fp}

withUrl :: Text -> Settings -> Settings
withUrl u s = s{urlSource = u}

data Settings = Settings
    { apiKeySource :: ApiKeySource
    , urlSource :: Text
    }

data AnthropicClient = AnthropicClient
    { anthropicManager :: Manager
    , apiKey :: ByteString
    , url :: Text
    }

resolveKey :: ApiKeySource -> IO ByteString
resolveKey FromEnv = do
    mkey <- lookupEnv "ANTHROPIC_API_KEY"
    case mkey of
        Nothing -> throwIO APIKeyNotFound
        Just key -> pure $ encodeUtf8 (pack key)
resolveKey (FromLiteral k) = pure (encodeUtf8 k)
resolveKey (FromFile fp) = do
    doesFileExist fp >>= \case
        True -> loadDotEnv (Just fp)
        False -> loadDotEnv Nothing
    mkey <- lookupEnv "ANTHROPIC_API_KEY"
    case mkey of
        Nothing -> throwIO APIKeyNotFound
        Just key -> pure $ encodeUtf8 (pack key)

newClient :: Settings -> IO AnthropicClient
newClient settings = do
    mgr <- newManager tlsManagerSettings
    key <- resolveKey (apiKeySource settings)
    pure $ AnthropicClient mgr key (urlSource settings)

-- | A @POST /messages@ request carrying @params@ as its JSON body.
messageRequest :: AnthropicClient -> MessageParams -> IO Request
messageRequest c params = do
    initReq <- parseRequest ("POST " <> unpack (url c) <> "/messages")
    pure
        initReq
            { requestHeaders =
                [ ("x-api-key", apiKey c)
                , ("anthropic-version", "2023-06-01")
                , ("content-type", "application/json")
                ]
            , requestBody = RequestBodyLBS (A.encode params)
            }
