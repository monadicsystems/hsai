module Okapi where

interpretResult :: Either ClientError (CreateMessageResponses Data.Response) -> IO (Either AIError Message)
interpretResult cmr = case cmr of
    Left r -> pure $ Left (ClientSide r)
    Right aResp -> case aResp of
        Created _ -> undefined
        Any resData -> do
            b <- resData . body
            let mmsg = A.decode @Message b
            case mmsg of
                Nothing -> pure $ Left (DecodingFailed b)
                Just m -> pure (Right m)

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
