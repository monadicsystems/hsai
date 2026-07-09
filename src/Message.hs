{-# LANGUAGE DeriveGeneric #-}

module Message where

import Data.Aeson qualified as Aeson
import Data.OpenApi (ToSchema (..), fromAesonOptions, genericDeclareNamedSchema)
import Data.Text (Text)
import GHC.Generics (Generic)

data ContentBlock = ContentBlock
    { type_ :: Text
    , text_ :: Text
    }
    deriving (Generic)

data Message = Message
    { id :: Text
    , container :: Maybe Aeson.Object
    , content :: [ContentBlock]
    , model :: Text
    , role :: Text
    , stop_details :: Maybe Aeson.Object
    , stop_reason :: Text
    , stop_sequence :: Maybe Text
    , type' :: Text
    , usage :: Aeson.Object
    }
    deriving (Generic)

instance Aeson.ToJSON ContentBlock where
    toJSON = Aeson.genericToJSON (messageOptions '_')
    toEncoding = Aeson.genericToEncoding (messageOptions '_')

instance Aeson.FromJSON ContentBlock where
    parseJSON = Aeson.genericParseJSON (messageOptions '_')

instance ToSchema ContentBlock where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions (messageOptions '_'))

{- | Shared encoding options: drop a trailing @'@ from field names so the
Haskell-reserved-word workaround @type'@ is serialized as @type@.
-}
messageOptions :: Char -> Aeson.Options
messageOptions c =
    Aeson.defaultOptions{Aeson.fieldLabelModifier = stripTrailingApostrophe}
  where
    stripTrailingApostrophe xs
        | not (null xs) && last xs == c = init xs
        | otherwise = xs

instance Aeson.ToJSON Message where
    toJSON = Aeson.genericToJSON (messageOptions '\'')
    toEncoding = Aeson.genericToEncoding (messageOptions '\'')

instance Aeson.FromJSON Message where
    parseJSON = Aeson.genericParseJSON (messageOptions '\'')

instance ToSchema Message where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions (messageOptions '\''))
