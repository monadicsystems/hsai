{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

{- | Errors, both the ones Anthropic sends us and the ones we raise ourselves.

'AnthropicError' and its parts model the JSON error body. 'AIError' is the
exception type this library throws.
-}
module Anthropic.Error (
    -- * The wire format
    AnthropicError (..),
    AnthropicAPIErrorBody (..),
    AnthropicErrorType (..),

    -- * Our exceptions
    AIError (..),
) where

import Anthropic.Encoding (anthropicOptions, enumOptions)
import Control.Exception (Exception)
import Data.Aeson (FromJSON (..), genericParseJSON)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as C8
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LC8
import Data.Text (Text, unpack)
import GHC.Generics (Generic)

data AnthropicError = AnthropicError
    { type_ :: Text
    , error_ :: AnthropicAPIErrorBody
    , requestId :: Maybe Text
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON AnthropicError where
    parseJSON = genericParseJSON anthropicOptions

{- | The inner @error@ object: @{"type":"overloaded_error","message":"Overloaded"}@.

This is also the payload of a mid-stream @error@ SSE event.
-}
data AnthropicAPIErrorBody = AnthropicAPIErrorBody
    { type_ :: AnthropicErrorType
    , message :: Text
    }
    deriving stock (Eq, Show, Generic)

instance FromJSON AnthropicAPIErrorBody where
    parseJSON = genericParseJSON anthropicOptions

-- | The @error.type@ tag. Serialized as @snake_case@ (@OverloadedError -> "overloaded_error"@).
data AnthropicErrorType
    = InvalidRequestError
    | AuthenticationError
    | BillingError
    | PermissionError
    | NotFoundError
    | ConflictError
    | RequestTooLarge
    | RateLimitError
    | APIError
    | TimeoutError
    | OverloadedError
    deriving stock (Eq, Show, Generic)

instance FromJSON AnthropicErrorType where
    parseJSON = genericParseJSON enumOptions

data AIError
    = APIKeyNotFound
    | FileNotFound FilePath
    | -- | A non-200 response, with the raw body.
      HttpError Int LBS.ByteString
    | -- | A @data:@ line we couldn't decode, with aeson's explanation.
      EventDecodeFailed ByteString String
    | -- | An @error@ event arrived mid-stream.
      StreamFailed AnthropicAPIErrorBody
    | GeneralError String
    deriving anyclass (Exception)

instance Show AIError where
    show APIKeyNotFound = "missing ANTHROPIC_API_KEY variable"
    show (FileNotFound fp) = "file not found: " <> fp
    show (HttpError status body) =
        "HTTP " <> show status <> ": " <> LC8.unpack body
    show (EventDecodeFailed line err) =
        "could not decode stream event: " <> err <> "\n  line: " <> C8.unpack line
    show (StreamFailed (AnthropicAPIErrorBody errType msg)) =
        "stream error (" <> show errType <> "): " <> unpack msg
    show (GeneralError msg) = msg
