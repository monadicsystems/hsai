{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

{- | The @model@ identifier. Kept as a 'Text' newtype so any current or future
model string (defaulting to @claude-opus-4-8@) round-trips without an enum
update. 'IsString' lets call sites keep using string literals.
-}
module Anthropic.Message.Model (Model (..)) where

import Data.Aeson (FromJSON, ToJSON)
import Data.OpenApi (ToSchema (..))
import Data.Proxy (Proxy (..))
import Data.String (IsString (..))
import Data.Text (Text, pack)
import GHC.Generics (Generic)

newtype Model = Model Text
    deriving stock (Eq, Show, Generic)
    deriving newtype (ToJSON, FromJSON)

instance IsString Model where
    fromString = Model . pack

instance ToSchema Model where
    declareNamedSchema _ = declareNamedSchema (Proxy :: Proxy Text)
