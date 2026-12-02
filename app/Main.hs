module Main (main) where

import qualified MiniLisp (interpret)

import System.IO

main :: IO ()
main = repl

repl :: IO ()
repl = do
    putStr "minilisp> "
    hFlush stdout
    eof <- isEOF
    if eof then putStrLn "Exited"
    else do
        command <- getLine
        putStrLn (show (MiniLisp.interpret command))
        repl

