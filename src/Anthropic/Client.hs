module Anthropic.Client where

import Anthropic.Error

import Control.Exception (throwIO)
import Data.ByteString (ByteString)
import Data.Text (Text, pack)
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
withUrl u s = s{baseUrl = u}

data Settings = Settings
    { apiKeySource :: ApiKeySource
    , baseUrl :: Text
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
    pure $ AnthropicClient mgr key (baseUrl settings)

{- | The text of the first text block in a response, if any.
firstText :: Vector ContentBlock -> Maybe Text
firstText bs = case [t | TextBlock{text = t} <- toList bs] of
    (x : _) -> Just x
    [] -> Nothing
-}
