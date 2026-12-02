module Main (main) where

import qualified MyLib (interpret)
import Test.Hspec (Spec, describe, hspec, it, shouldBe)

testAdd :: Spec
testAdd = it "adds" $
    MyLib.interpret "(+ 1 2)" `shouldBe` Just 3

testSub :: Spec
testSub = it "subtracts" $
    MyLib.interpret "(- 10 3)" `shouldBe` Just 7

testMul :: Spec
testMul = it "multiplies" $
    MyLib.interpret "(* 2 3)" `shouldBe` Just 6

testDiv :: Spec
testDiv = it "divides" $
    MyLib.interpret "(/ 8 2)" `shouldBe` Just 4

testNested :: Spec
testNested = it "evaluates nested expressions" $
    MyLib.interpret "(+ (- (* 15 2) 8) (* (/ 6 3) 10))" `shouldBe` Just 42

main :: IO ()
main = hspec $ describe "interpret" $ do
    testAdd
    testSub
    testMul
    testDiv
    testNested
