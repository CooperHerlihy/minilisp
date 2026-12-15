{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified MiniLisp
import Test.Hspec (Spec, describe, hspec, it, shouldBe)

parsed :: String -> Maybe [String]
parsed = either (const Nothing) (Just . map show) . MiniLisp.parse . T.pack

value :: Either Text (MiniLisp.Context, Double) -> Maybe Double
value = either (const Nothing) (Just . snd)

bound :: String -> Either Text (MiniLisp.Context, Double) -> Maybe Double
bound name = either (const Nothing) (MiniLisp.ctxtGetVar (T.pack name) . fst)

parseSpec :: Spec
parseSpec = describe "parse" $ do
    it "parses a literal" $
        parsed "3" `shouldBe` Just ["AstLiteral 3.0"]
    it "parses a decimal literal" $
        parsed "2.5" `shouldBe` Just ["AstLiteral 2.5"]
    it "parses a negative literal" $
        parsed "-3" `shouldBe` Just ["AstLiteral (-3.0)"]
    it "parses a name" $
        parsed "foo" `shouldBe` Just ["AstIdentifier \"foo\""]
    it "parses defvar" $
        parsed "(defvar x 5)" `shouldBe` Just ["AstDefvar \"x\" (AstLiteral 5.0)"]
    it "parses defvar with a name as its value" $
        parsed "(defvar y x)" `shouldBe` Just ["AstDefvar \"y\" (AstIdentifier \"x\")"]
    it "parses add" $
        parsed "(+ 1 2)" `shouldBe` Just ["AstAdd [AstLiteral 1.0,AstLiteral 2.0]"]
    it "parses sub, mul and div" $ do
        parsed "(- 10 3)" `shouldBe` Just ["AstSub [AstLiteral 10.0,AstLiteral 3.0]"]
        parsed "(* 2 3)" `shouldBe` Just ["AstMul [AstLiteral 2.0,AstLiteral 3.0]"]
        parsed "(/ 8 2)" `shouldBe` Just ["AstDiv [AstLiteral 8.0,AstLiteral 2.0]"]
    it "parses functions with no arguments" $ do
        parsed "(+)" `shouldBe` Just ["AstAdd []"]
        parsed "(-)" `shouldBe` Just ["AstSub []"]
        parsed "(*)" `shouldBe` Just ["AstMul []"]
        parsed "(/)" `shouldBe` Just ["AstDiv []"]
    it "parses nested expressions" $
        parsed "(+ 1 (* 2 3))" `shouldBe` Just ["AstAdd [AstLiteral 1.0,AstMul [AstLiteral 2.0,AstLiteral 3.0]]"]
    it "parses multiple expressions" $
        parsed "1 2" `shouldBe` Just ["AstLiteral 1.0", "AstLiteral 2.0"]
    it "ignores extra whitespace" $
        parsed "( + 1   2 )" `shouldBe` Just ["AstAdd [AstLiteral 1.0,AstLiteral 2.0]"]
    it "rejects an empty string" $
        parsed "" `shouldBe` Nothing
    it "rejects whitespace only input" $
        parsed " \t\n " `shouldBe` Nothing
    it "rejects unbalanced parentheses" $
        parsed "(+ 1" `shouldBe` Nothing
    it "rejects a stray closing parenthesis" $
        parsed ")" `shouldBe` Nothing
    it "rejects an unknown function" $
        parsed "(unknown 1)" `shouldBe` Nothing
    it "rejects defvar without a value" $
        parsed "(defvar x)" `shouldBe` Nothing

contextSpec :: Spec
contextSpec = describe "context" $ do
    it "has no bindings when new" $
        MiniLisp.ctxtGetVar "x" MiniLisp.ctxtNew `shouldBe` Nothing
    it "adds a binding" $
        MiniLisp.ctxtGetVar "x" (MiniLisp.ctxtAddVar "x" 5 MiniLisp.ctxtNew) `shouldBe` Just 5
    it "overwrites an existing binding" $
        MiniLisp.ctxtGetVar "x" (MiniLisp.ctxtAddVar "x" 6 (MiniLisp.ctxtAddVar "x" 5 MiniLisp.ctxtNew)) `shouldBe` Just 6
    it "does not modify the original context" $ do
        let original = MiniLisp.ctxtAddVar "x" 1 MiniLisp.ctxtNew
            updated = MiniLisp.ctxtAddVar "x" 2 original
        MiniLisp.ctxtGetVar "x" original `shouldBe` Just 1
        MiniLisp.ctxtGetVar "x" updated `shouldBe` Just 2
    it "keeps different names independent" $ do
        let ctx = MiniLisp.ctxtAddVar "y" 2 (MiniLisp.ctxtAddVar "x" 1 MiniLisp.ctxtNew)
        MiniLisp.ctxtGetVar "x" ctx `shouldBe` Just 1
        MiniLisp.ctxtGetVar "y" ctx `shouldBe` Just 2
        MiniLisp.ctxtGetVar "z" ctx `shouldBe` Nothing

executeSpec :: Spec
executeSpec = describe "MiniLisp.execute" $ do
    it "evaluates a literal" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstLiteral 3)) `shouldBe` Just 3
    it "looks up a name in the context" $
        value (MiniLisp.execute (MiniLisp.ctxtAddVar "x" 5 MiniLisp.ctxtNew) (MiniLisp.AstIdentifier "x")) `shouldBe` Just 5
    it "fails on an unbound name" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstIdentifier "x")) `shouldBe` Nothing
    it "adds its arguments" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstAdd [MiniLisp.AstLiteral 1, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 3])) `shouldBe` Just 6
    it "returns 0 for an empty addition" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstAdd [])) `shouldBe` Just 0
    it "subtracts its arguments" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstSub [MiniLisp.AstLiteral 10, MiniLisp.AstLiteral 3])) `shouldBe` Just 7
    it "subtracts three or more arguments from left to right" $ do
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstSub [MiniLisp.AstLiteral 10, MiniLisp.AstLiteral 3, MiniLisp.AstLiteral 2])) `shouldBe` Just 5
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstSub [MiniLisp.AstLiteral 100, MiniLisp.AstLiteral 10, MiniLisp.AstLiteral 5, MiniLisp.AstLiteral 2])) `shouldBe` Just 83
    it "returns 0 for an empty subtraction" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstSub [])) `shouldBe` Just 0
    it "multiplies its arguments" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstMul [MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 3, MiniLisp.AstLiteral 4])) `shouldBe` Just 24
    it "returns the identity for an empty multiplication" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstMul [])) `shouldBe` Just 1
    it "handles a single multiplication argument" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstMul [MiniLisp.AstLiteral 5])) `shouldBe` Just 5
    it "divides its arguments" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 8, MiniLisp.AstLiteral 2])) `shouldBe` Just 4
    it "divides three or more arguments from left to right" $ do
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 8, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 2])) `shouldBe` Just 2
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 96, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 2])) `shouldBe` Just 12
    it "returns the identity for an empty division" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDiv [])) `shouldBe` Just 1
    it "handles a single division argument" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 5])) `shouldBe` Just 5
    it "produces fractional results" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 7, MiniLisp.AstLiteral 2])) `shouldBe` Just 3.5
    it "evaluates defvar and binds the value" $ do
        let result = MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 5))
        value result `shouldBe` Just 5
        bound "x" result `shouldBe` Just 5
    it "fails defvar when its value fails" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstDefvar "x" (MiniLisp.AstIdentifier "missing"))) `shouldBe` Nothing
    it "threads bindings through nested execution" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstAdd [MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 2), MiniLisp.AstIdentifier "x"])) `shouldBe` Just 4
    it "threads bindings through left-associated arguments" $ do
        let result = MiniLisp.execute MiniLisp.ctxtNew
                (MiniLisp.AstSub
                    [ MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 10)
                    , MiniLisp.AstIdentifier "x"
                    , MiniLisp.AstIdentifier "x"
                    ])
        value result `shouldBe` Just (-10)
        bound "x" result `shouldBe` Just 10
    it "propagates failure from an argument" $
        value (MiniLisp.execute MiniLisp.ctxtNew (MiniLisp.AstAdd [MiniLisp.AstLiteral 1, MiniLisp.AstIdentifier "missing"])) `shouldBe` Nothing
    it "leaves the input context unchanged" $ do
        let original = MiniLisp.ctxtAddVar "x" 1 MiniLisp.ctxtNew
        value (MiniLisp.execute original (MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 2))) `shouldBe` Just 2
        MiniLisp.ctxtGetVar "x" original `shouldBe` Just 1

interpretSpec :: Spec
interpretSpec = describe "MiniLisp.interpret" $ do
    it "evaluates addition" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "(+ 1 2 3)") `shouldBe` Just 6
    it "evaluates subtraction" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "(- 10 3)") `shouldBe` Just 7
    it "evaluates multiplication" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "(* 2 3 4)") `shouldBe` Just 24
    it "evaluates division" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "(/ 8 2)") `shouldBe` Just 4
    it "evaluates multi-argument operators from left to right" $ do
        value (MiniLisp.interpret MiniLisp.ctxtNew "(- 10 3 2)") `shouldBe` Just 5
        value (MiniLisp.interpret MiniLisp.ctxtNew "(/ 8 2 2)") `shouldBe` Just 2
        value (MiniLisp.interpret MiniLisp.ctxtNew "(* (- 20 5 3) (/ 16 2 2))") `shouldBe` Just 48
    it "evaluates nested expressions" $ do
        value (MiniLisp.interpret MiniLisp.ctxtNew "(* (- 15 8) (/ 6 3))") `shouldBe` Just 14
        value (MiniLisp.interpret MiniLisp.ctxtNew "(+ (- (* 15 2) 8) (* (/ 6 3) 10))") `shouldBe` Just 42
    it "evaluates a single literal" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "42") `shouldBe` Just 42
    it "reads names from the given context" $
        value (MiniLisp.interpret (MiniLisp.ctxtAddVar "x" 10 MiniLisp.ctxtNew) "(+ x 5)") `shouldBe` Just 15
    it "returns the updated context with the value" $ do
        let result = MiniLisp.interpret MiniLisp.ctxtNew "(defvar x 3)"
        value result `shouldBe` Just 3
        bound "x" result `shouldBe` Just 3
    it "evaluates multiple expressions in one input" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "(defvar x 3) (+ x 4)") `shouldBe` Just 7
    it "preserves definitions when the context is threaded" $
        (either (const Nothing) Just
            (do (ctx, _) <- MiniLisp.interpret MiniLisp.ctxtNew "(defvar x 5)"
                (_, result) <- MiniLisp.interpret ctx "(* x 2)"
                pure result)) `shouldBe` Just 10
    it "fails on empty input" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "") `shouldBe` Nothing
    it "fails on whitespace only input" $
        value (MiniLisp.interpret MiniLisp.ctxtNew " \t\n ") `shouldBe` Nothing
    it "fails on invalid syntax" $ do
        value (MiniLisp.interpret MiniLisp.ctxtNew "(+ 1") `shouldBe` Nothing
        value (MiniLisp.interpret MiniLisp.ctxtNew ")") `shouldBe` Nothing
    it "fails on an unbound name" $
        value (MiniLisp.interpret MiniLisp.ctxtNew "x") `shouldBe` Nothing

main :: IO ()
main = hspec $ do
    parseSpec
    contextSpec
    executeSpec
    interpretSpec
