module Main (main) where

import qualified MiniLisp (interpret)
import Test.Hspec (Spec, describe, hspec, it, shouldBe)

testAdd :: Spec
testAdd = it "adds" $
    MiniLisp.interpret "(+ 1 2)" `shouldBe` Just 3

testSub :: Spec
testSub = it "subtracts" $
    MiniLisp.interpret "(- 10 3)" `shouldBe` Just 7

testMul :: Spec
testMul = it "multiplies" $
    MiniLisp.interpret "(* 2 3)" `shouldBe` Just 6

testDiv :: Spec
testDiv = it "divides" $
    MiniLisp.interpret "(/ 8 2)" `shouldBe` Just 4

testNested :: Spec
testNested = it "evaluates nested expressions" $
    MiniLisp.interpret "(+ (- (* 15 2) 8) (* (/ 6 3) 10))" `shouldBe` Just 42

main :: IO ()
main = hspec $ describe "interpret" $ do
    testAdd
    testSub
    testMul
    testDiv
    testNested
