{-# LANGUAGE OverloadedStrings #-}

module Anthropic.Tools
    ( ToolChoice (..)
    , Tool (..)
    , ToolUnion (..)
    ) where

import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.Maybe (catMaybes)
import Data.Text (Text)

-- | How the model is allowed to use tools.
data ToolChoice
    = ToolChoiceAuto (Maybe Bool)
    | ToolChoiceAny (Maybe Bool)
    | ToolChoiceTool Text (Maybe Bool)
    | ToolChoiceNone
    deriving (Show)

disableParallel :: Maybe Bool -> [Pair]
disableParallel = maybe [] (\b -> ["disable_parallel_tool_use" .= b])

instance ToJSON ToolChoice where
    toJSON (ToolChoiceAuto d) =
        object (("type" .= String "auto") : disableParallel d)
    toJSON (ToolChoiceAny d) =
        object (("type" .= String "any") : disableParallel d)
    toJSON (ToolChoiceTool n d) =
        object (["type" .= String "tool", "name" .= n] <> disableParallel d)
    toJSON ToolChoiceNone =
        object ["type" .= String "none"]

-- | A user-defined (custom) tool. @input_schema@ is a raw JSON Schema value.
data Tool = Tool
    { toolName :: Text
    , toolDescription :: Maybe Text
    , toolInputSchema :: Value
    }
    deriving (Show)

instance ToJSON Tool where
    toJSON t =
        object $
            [ "name" .= toolName t
            , "input_schema" .= toolInputSchema t
            ]
                <> catMaybes [("description" .=) <$> toolDescription t]

-- | The @tools@ array is a union of tool kinds. For now only custom tools are
-- modeled; server tools (web search, code execution, …) can be added as extra
-- constructors here.
newtype ToolUnion = ToolCustom Tool
    deriving (Show)

instance ToJSON ToolUnion where
    toJSON (ToolCustom t) = toJSON t
