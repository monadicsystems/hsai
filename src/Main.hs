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
import Data.Text (Text, pack)
import Data.Text.IO qualified as TIO
import Data.Vector (Vector, empty, fromList, toList)
import GHC.Generics (Generic)
import Message (ContentBlock (..), Message (..))
import Message.MessageParam (Content (..), MessageParam (..), MessageParams, Role (..), messageParams)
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

-- | The text of the first text block in a response, if any.
firstText :: Vector ContentBlock -> Maybe Text
firstText bs = case [t | TextBlock{text = t} <- toList bs] of
    (x : _) -> Just x
    [] -> Nothing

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
    let loop h = do
            putStr "you> "
            l <- pack <$> getLine
            let msgs = h <> fromList [MessageParam{role = User, content = ContentText l}]
            bs <- createMessage c (messageParams "claude-opus-4-8" 1024 msgs)
            case Aeson.eitherDecode bs :: Either String Message of
                Left err -> putStr ("parsing failed: " <> err <> "\n") >> loop h
                Right msg -> case firstText msg.content of
                    Nothing -> putStr "no text in response\n" >> loop h
                    Just t -> do
                        TIO.putStr $ "chat> " <> t <> "\n"
                        loop (msgs <> fromList [MessageParam{role = msg.role, content = ContentText t}])
    loop empty
