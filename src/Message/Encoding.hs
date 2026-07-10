{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Shared JSON/schema encoding conventions for the Anthropic wire format.

Anthropic serializes fields in @snake_case@ and discriminates tagged unions on a
@type@ field. Haskell record fields are written in @camelCase@ with a trailing
underscore escaping reserved words (@type_@, @data_@). These 'Aeson.Options'
translate between the two so every request/response type derives its JSON and
'ToSchema' instances the same way.
-}
module Message.Encoding
    ( -- * Aeson options
      anthropicOptions
    , passthroughOptions
    , enumOptions
    , taggedOptions
    , untaggedOptions

      -- * Name mangling helpers
    , stripTrailingUnderscore
    , dropPrefix
    , dropSuffix

      -- * Arbitrary JSON payloads
    , RawJSON (..)
    ) where

import Data.Aeson (FromJSON (..), Options (..), SumEncoding (..), ToJSON (..), Value, camelTo2, defaultOptions)
import Data.List (isSuffixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import Data.OpenApi (NamedSchema (..), ToSchema (..))
import GHC.Generics (Generic)

-- | Drop a single trailing @'_'@ so @type_@ serializes as @type@.
stripTrailingUnderscore :: String -> String
stripTrailingUnderscore xs
    | not (null xs) && last xs == '_' = init xs
    | otherwise = xs

-- | Remove a constructor-name prefix, e.g. @dropPrefix "ToolChoice" "ToolChoiceAuto" == "Auto"@.
dropPrefix :: String -> String -> String
dropPrefix pre s = fromMaybe s (stripPrefix pre s)

-- | Remove a constructor-name suffix, e.g. @dropSuffix "BlockParam" "TextBlockParam" == "Text"@.
dropSuffix :: String -> String -> String
dropSuffix suf s
    | suf `isSuffixOf` s = take (length s - length suf) s
    | otherwise = s

-- | Records: @camelCase@ fields become @snake_case@, and @Nothing@ fields are omitted.
anthropicOptions :: Options
anthropicOptions =
    defaultOptions
        { fieldLabelModifier = camelTo2 '_' . stripTrailingUnderscore
        , omitNothingFields = True
        }

{- | Records whose Haskell fields are already spelled exactly as the wire keys
(used where 'camelTo2' can't reproduce the key, e.g. @ephemeral_5m_input_tokens@).
-}
passthroughOptions :: Options
passthroughOptions =
    defaultOptions
        { fieldLabelModifier = stripTrailingUnderscore
        , omitNothingFields = True
        }

-- | Nullary sum types serialized as @snake_case@ strings (@EndTurn -> "end_turn"@).
enumOptions :: Options
enumOptions = defaultOptions{constructorTagModifier = camelTo2 '_'}

{- | Tagged unions discriminated on a @type@ field, with the variant's record
fields inlined alongside it. The argument maps a constructor name to its @type@
value (typically @'camelTo2' \'_\' . 'dropSuffix' "BlockParam"@ or similar).
-}
taggedOptions :: (String -> String) -> Options
taggedOptions f =
    defaultOptions
        { sumEncoding = TaggedObject "type" "value"
        , constructorTagModifier = f
        , fieldLabelModifier = camelTo2 '_' . stripTrailingUnderscore
        , omitNothingFields = True
        }

-- | Untagged unions, e.g. a value that is either a bare string or an array.
untaggedOptions :: Options
untaggedOptions = defaultOptions{sumEncoding = UntaggedValue}

{- | An opaque JSON payload (tool inputs, JSON-schema documents, citation
configs) carried through verbatim. Its schema is the unconstrained object.
-}
newtype RawJSON = RawJSON Value
    deriving stock (Eq, Show, Generic)

instance ToJSON RawJSON where
    toJSON (RawJSON v) = v

instance FromJSON RawJSON where
    parseJSON = pure . RawJSON

instance ToSchema RawJSON where
    declareNamedSchema _ = pure (NamedSchema (Just "RawJSON") mempty)
