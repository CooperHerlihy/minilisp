module Main (main) where

import qualified MiniLisp (interpret)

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
main = runInputT settings $ withInterrupt loop
  where
    settings = defaultSettings { historyFile = Just ".minilisp_history" }

loop :: InputT IO ()
loop = handleInterrupt (outputStrLn "" >> loop) $ do
    minput <- getInputLine "minilisp> "
    case minput of
        Nothing -> pure ()
        Just line -> case words line of
            [] -> loop
            ("help":_) -> outputStr helpText >> loop
            ("quit":_) -> pure ()
            _ -> do
                case MiniLisp.interpret line of
                    Just value -> outputStrLn (show value)
                    Nothing -> outputStrLn "Could not parse input"
                loop

helpText :: String
helpText = unlines
    [ "Commands:"
    , "  help   show this message"
    , "  quit   exit the REPL"
    ]
