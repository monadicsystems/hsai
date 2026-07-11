{-# LANGUAGE DeriveAnyClass #-}

module Anthropic.Error where

import Control.Exception (Exception)
import Data.ByteString.Lazy (ByteString)
import Okapi (ClientError)

data AIError
    = APIKeyNotFound
    | FileNotFound FilePath
    | ClientSide ClientError
    | DecodingFailed ByteString
    deriving (Exception)
instance Show AIError where
    show APIKeyNotFound = "missing ANTHROPIC_API_KEY variable"
    show (FileNotFound fp) = "File: " <> fp <> " not found"
    show (ClientSide err) = show err
    show (DecodingFailed bs) = "Failed to parse: " <> show bs
