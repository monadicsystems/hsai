{-# LANGUAGE RecordWildCards #-}

module Main where

import Anthropic
import Anthropic.Client
import Anthropic.Message
import Anthropic.Message.MessageParam (MessageParam)
import Data.Text (pack)
import Data.Text.IO qualified as TIO
import Data.Vector qualified as V
import System.IO (BufferMode (NoBuffering), hSetBuffering, isEOF, stdout)

main :: IO ()
main = do
    c <- newClient (withKeyFilePath "./.env" anthropicSettings)
    hSetBuffering stdout NoBuffering
    let history = [] :: [MessageParam]
    putStrLn "chat ready. ctrl-d to quit."
    let loop h = do
            putStr "\nyou> "
            eof <- isEOF
            if eof
                then putStrLn "bye"
                else do
                    l <- getLine
                    if null l
                        then loop h
                        else do
                            let h' = h ++ [user (pack l)]
                            mresp <- chat c (messageParams "claude-opus-4-8" 1024 h')
                            case mresp of
                                Left err -> print err >> loop h'
                                Right Message{..} -> do
                                    putStr "claude> "
                                    mapM_ (\(TextBlock t _) -> TIO.putStr t) content
                                    let h'' = h' ++ [assistant (foldl (<>) "" (V.map (\(TextBlock t _) -> t) content))]
                                    loop h''
    loop history
