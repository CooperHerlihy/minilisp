module Main (main) where

import qualified MyLib (interpret)

main :: IO ()
main = do
    putStrLn $ show $ MyLib.interpret "(+ (- (* 15 2) 8) (* (/ 6 3) 10))"

