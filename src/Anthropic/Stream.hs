{-# LANGUAGE OverloadedStrings #-}

module Anthropic.Stream (
    streamChat,
) where

import Anthropic.Client (AnthropicClient (..), messageRequest)
import Anthropic.Error (AIError (..))
import Anthropic.Message
import Anthropic.Message.MessageParam (MessageParams)
import Anthropic.Stream.Delta
import Anthropic.Stream.Delta (Delta (..))
import Anthropic.Stream.StreamEvent (StreamEvent (..))
import Control.Exception (catch, throwIO, try)
import Control.Monad (foldM)
import Data.Aeson (decode, eitherDecodeStrict)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as C8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isSpace)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector (fromList)
import Network.HTTP.Client
import Network.HTTP.Types qualified as HTTP

data Acc = Acc
    { skeleton :: Maybe Message
    , blocks :: IntMap ContentBlock
    , finalReason :: Maybe StopReason
    , finalSeq :: Maybe Text
    , outTokens :: Maybe Integer
    }

streamChat ::
    AnthropicClient ->
    MessageParams ->
    (StreamEvent -> IO ()) ->
    IO (Either AIError Message)
streamChat c params sink =
    try @AIError go
        `catch` \e -> pure (Left (GeneralError (show (e :: HttpException))))
  where
    go = do
        req <- messageRequest c params
        withResponse req (anthropicManager c) $ \r ->
            case HTTP.statusCode (responseStatus r) of
                200 -> drain sink (responseBody r) BS.empty emptyAcc
                status -> do
                    chunks <- brConsume (responseBody r)
                    throwIO (HttpError status (LBS.fromChunks chunks))

emptyAcc :: Acc
emptyAcc = Acc Nothing IM.empty Nothing Nothing Nothing

applyEvent :: Acc -> StreamEvent -> Acc
applyEvent acc = \case
    MessageStart m -> acc{skeleton = Just m}
    ContentBlockStart i b -> acc{blocks = IM.insert (fromInteger i) b acc.blocks}
    ContentBlockDelta i d -> acc{blocks = IM.adjust (append d) (fromInteger i) acc.blocks}
    MessageDelta body u -> acc{finalReason = body.stopReason, finalSeq = body.stopSequence, outTokens = Just u.outputTokens}
    _ -> acc
  where
    append (TextDelta t) (TextBlock old cs) = TextBlock (old <> t) cs
    append (ThinkingDelta t) (ThinkingBlock th s) = ThinkingBlock (th <> t) s
    append (SignatureDelta s) (ThinkingBlock th _) = ThinkingBlock th s
    append _ b = b

finalize :: Acc -> Either AIError Message
finalize acc = case acc.skeleton of
    Nothing -> Left (GeneralError "stream ended without message_start")
    Just m ->
        let u = m.usage
         in Right
                m
                    { content = fromList (IM.elems acc.blocks)
                    , stopReason = acc.finalReason
                    , stopSequence = acc.finalSeq
                    , usage = u{outputTokens = fromMaybe 0 acc.outTokens}
                    }

drain ::
    (StreamEvent -> IO ()) ->
    BodyReader ->
    ByteString ->
    Acc ->
    IO Message
drain sink body buffer acc = do
    chunk <- brRead body
    if BS.null chunk
        then either throwIO pure (finalize acc)
        else do
            let (complete, leftover) = splitLines (buffer <> chunk)
            acc' <- foldM step acc complete
            drain sink body leftover acc'
  where
    step a line = case decodeLine line of
        Nothing -> pure a
        Just (Left err) -> throwIO (EventDecodeFailed line err)
        Just (Right event) -> do
            sink event
            case event of
                StreamError e -> throwIO (StreamFailed e)
                _ -> pure (applyEvent a event)

splitLines :: ByteString -> ([ByteString], ByteString)
splitLines buffer = (init parts, last parts)
  where
    parts = C8.split '\n' buffer

dataLine :: ByteString -> Maybe ByteString
dataLine line
    | "data:" `C8.isPrefixOf` line = Just (strip (C8.drop 5 line))
    | otherwise = Nothing
  where
    strip = C8.dropWhileEnd isSpace . C8.dropWhile isSpace

decodeLine :: ByteString -> Maybe (Either String StreamEvent)
decodeLine = fmap eitherDecodeStrict . dataLine
