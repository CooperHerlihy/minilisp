module Main (main) where

import Data.Text (Text)
import qualified Data.Text as T

import qualified MiniLisp

import System.Console.Haskeline
    ( InputT
    , defaultSettings
    , getInputLine
    , handleInterrupt
    , historyFile
    , outputStr
    , outputStrLn
    , runInputT
    , withInterrupt
    )

main :: IO ()
main = runInputT settings $ withInterrupt (loop MiniLisp.ctxtNew)
  where
    settings = defaultSettings { historyFile = Just ".minilisp_history" }

loop :: MiniLisp.Context -> InputT IO ()
loop context = handleInterrupt (outputStrLn "" >> loop context) $ do
    minput <- getInputLine "minilisp> "
    case minput of
        Nothing -> pure ()
        Just line -> case words line of
            [] -> loop context
            (":help":_) -> outputStr helpText >> loop context
            (":quit":_) -> pure ()
            (":clear":_) -> loop MiniLisp.ctxtNew
            _ -> case MiniLisp.interpret context (T.pack line) of
                Left msg -> do
                    outputStrLn (T.unpack msg)
                    loop context
                Right (newContext, value) -> do
                    outputStrLn (show value)
                    loop newContext

helpText :: String
helpText = unlines
    [ "Commands:"
    , "  :help   show this message"
    , "  :quit   exit the REPL"
    , "  :clear  clear the current context"
    ]
