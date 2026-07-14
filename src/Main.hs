{-# LANGUAGE FieldSelectors #-}

module Main where

import Anthropic
import Anthropic.Client
import Anthropic.Error (AIError)
import Anthropic.Message
import Anthropic.Message.MessageParam (MessageParam (content), MessageParams (stream))
import Data.Text (pack)
import Data.Vector ((!))
import System.IO (BufferMode (NoBuffering), hSetBuffering, isEOF, stdout)

main :: IO ()
main = do
    c <- newClient anthropicSettings
    hSetBuffering stdout NoBuffering
    putStrLn "chat ready. ctrl-d to quit."
    loop c []

loop :: AnthropicClient -> [MessageParam] -> IO ()
loop c history = do
    putStr "\nyou> "
    eof <- isEOF
    if eof
        then putStrLn "\nbye"
        else do
            line <- getLine
            if null line
                then loop c history
                else do
                    let asked = history ++ [user (pack line)]
                    putStr "\nclaude> "
                    result <- chat c (messageParams "claude-opus-4-8" 1024 asked){stream = Just True}
                    case result of
                        Left err -> do
                            putStrLn ("\n[error] " <> show (err :: AIError))
                            loop c history
                        Right reply -> do
                            case reply.content ! 0 of
                                TextBlock t _ -> do
                                    print t
                                    loop c (history ++ [assistant t])
                                _ -> undefined
