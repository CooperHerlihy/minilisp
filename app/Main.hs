module Main (main) where

import qualified MiniLisp (interpret)

main :: IO ()
main = do
    putStrLn $ show $ MiniLisp.interpret "(+ (- (* 15 2) 8) (* (/ 6 3) 10))"

