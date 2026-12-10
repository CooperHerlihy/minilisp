module Main (main) where

import qualified MiniLisp
import Test.Hspec (Spec, describe, hspec, it, shouldBe)

parsed :: String -> Maybe [String]
parsed = fmap (map show) . MiniLisp.parse

value :: Maybe (MiniLisp.Context, Double) -> Maybe Double
value = fmap snd

bound :: String -> Maybe (MiniLisp.Context, Double) -> Maybe Double
bound name = (>>= MiniLisp.contextGet name . fst)

parseSpec :: Spec
parseSpec = describe "parse" $ do
    it "parses an empty string as no expressions" $
        parsed "" `shouldBe` Just []
    it "ignores whitespace only input" $
        parsed " \t\n " `shouldBe` Just []
    it "parses a literal" $
        parsed "3" `shouldBe` Just ["AstLiteral 3.0"]
    it "parses a decimal literal" $
        parsed "2.5" `shouldBe` Just ["AstLiteral 2.5"]
    it "parses a negative literal" $
        parsed "-3" `shouldBe` Just ["AstLiteral (-3.0)"]
    it "parses a name" $
        parsed "foo" `shouldBe` Just ["AstName \"foo\""]
    it "parses defvar" $
        parsed "(defvar x 5)" `shouldBe` Just ["AstDefvar \"x\" (AstLiteral 5.0)"]
    it "parses defvar with a name as its value" $
        parsed "(defvar y x)" `shouldBe` Just ["AstDefvar \"y\" (AstName \"x\")"]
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
        MiniLisp.contextGet "x" MiniLisp.contextNew `shouldBe` Nothing
    it "adds a binding" $
        MiniLisp.contextGet "x" (MiniLisp.contextAdd "x" 5 MiniLisp.contextNew) `shouldBe` Just 5
    it "overwrites an existing binding" $
        MiniLisp.contextGet "x" (MiniLisp.contextAdd "x" 6 (MiniLisp.contextAdd "x" 5 MiniLisp.contextNew)) `shouldBe` Just 6
    it "does not modify the original context" $ do
        let original = MiniLisp.contextAdd "x" 1 MiniLisp.contextNew
            updated = MiniLisp.contextAdd "x" 2 original
        MiniLisp.contextGet "x" original `shouldBe` Just 1
        MiniLisp.contextGet "x" updated `shouldBe` Just 2
    it "keeps different names independent" $ do
        let ctx = MiniLisp.contextAdd "y" 2 (MiniLisp.contextAdd "x" 1 MiniLisp.contextNew)
        MiniLisp.contextGet "x" ctx `shouldBe` Just 1
        MiniLisp.contextGet "y" ctx `shouldBe` Just 2
        MiniLisp.contextGet "z" ctx `shouldBe` Nothing

executeSpec :: Spec
executeSpec = describe "MiniLisp.execute" $ do
    it "evaluates a literal" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstLiteral 3)) `shouldBe` Just 3
    it "looks up a name in the context" $
        value (MiniLisp.execute (MiniLisp.contextAdd "x" 5 MiniLisp.contextNew) (MiniLisp.AstName "x")) `shouldBe` Just 5
    it "fails on an unbound name" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstName "x")) `shouldBe` Nothing
    it "adds its arguments" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstAdd [MiniLisp.AstLiteral 1, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 3])) `shouldBe` Just 6
    it "returns 0 for an empty addition" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstAdd [])) `shouldBe` Just 0
    it "subtracts its arguments" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstSub [MiniLisp.AstLiteral 10, MiniLisp.AstLiteral 3])) `shouldBe` Just 7
    it "subtracts three or more arguments from left to right" $ do
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstSub [MiniLisp.AstLiteral 10, MiniLisp.AstLiteral 3, MiniLisp.AstLiteral 2])) `shouldBe` Just 5
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstSub [MiniLisp.AstLiteral 100, MiniLisp.AstLiteral 10, MiniLisp.AstLiteral 5, MiniLisp.AstLiteral 2])) `shouldBe` Just 83
    it "returns 0 for an empty subtraction" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstSub [])) `shouldBe` Just 0
    it "multiplies its arguments" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstMul [MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 3, MiniLisp.AstLiteral 4])) `shouldBe` Just 24
    it "returns the identity for an empty multiplication" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstMul [])) `shouldBe` Just 1
    it "handles a single multiplication argument" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstMul [MiniLisp.AstLiteral 5])) `shouldBe` Just 5
    it "divides its arguments" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 8, MiniLisp.AstLiteral 2])) `shouldBe` Just 4
    it "divides three or more arguments from left to right" $ do
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 8, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 2])) `shouldBe` Just 2
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 96, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 2, MiniLisp.AstLiteral 2])) `shouldBe` Just 12
    it "returns the identity for an empty division" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDiv [])) `shouldBe` Just 1
    it "handles a single division argument" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 5])) `shouldBe` Just 5
    it "produces fractional results" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDiv [MiniLisp.AstLiteral 7, MiniLisp.AstLiteral 2])) `shouldBe` Just 3.5
    it "evaluates defvar and binds the value" $ do
        let result = MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 5))
        value result `shouldBe` Just 5
        bound "x" result `shouldBe` Just 5
    it "fails defvar when its value fails" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstDefvar "x" (MiniLisp.AstName "missing"))) `shouldBe` Nothing
    it "threads bindings through nested execution" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstAdd [MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 2), MiniLisp.AstName "x"])) `shouldBe` Just 4
    it "threads bindings through left-associated arguments" $ do
        let result = MiniLisp.execute MiniLisp.contextNew
                (MiniLisp.AstSub
                    [ MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 10)
                    , MiniLisp.AstName "x"
                    , MiniLisp.AstName "x"
                    ])
        value result `shouldBe` Just (-10)
        bound "x" result `shouldBe` Just 10
    it "propagates failure from an argument" $
        value (MiniLisp.execute MiniLisp.contextNew (MiniLisp.AstAdd [MiniLisp.AstLiteral 1, MiniLisp.AstName "missing"])) `shouldBe` Nothing
    it "leaves the input context unchanged" $ do
        let original = MiniLisp.contextAdd "x" 1 MiniLisp.contextNew
        value (MiniLisp.execute original (MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 2))) `shouldBe` Just 2
        MiniLisp.contextGet "x" original `shouldBe` Just 1

executeSeqSpec :: Spec
executeSeqSpec = describe "MiniLisp.executeSeq" $ do
    it "fails on an empty sequence" $
        value (MiniLisp.executeSeq MiniLisp.contextNew []) `shouldBe` Nothing
    it "returns the value of a single expression" $
        value (MiniLisp.executeSeq MiniLisp.contextNew [MiniLisp.AstLiteral 7]) `shouldBe` Just 7
    it "threads the context between expressions" $ do
        let result = MiniLisp.executeSeq MiniLisp.contextNew
                [ MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 5)
                , MiniLisp.AstAdd [MiniLisp.AstName "x", MiniLisp.AstLiteral 1]
                ]
        value result `shouldBe` Just 6
        bound "x" result `shouldBe` Just 5
    it "fails when an intermediate expression fails" $
        value (MiniLisp.executeSeq MiniLisp.contextNew [MiniLisp.AstLiteral 1, MiniLisp.AstName "missing", MiniLisp.AstLiteral 3]) `shouldBe` Nothing
    it "fails when the final expression fails" $
        value (MiniLisp.executeSeq MiniLisp.contextNew [MiniLisp.AstDefvar "x" (MiniLisp.AstLiteral 1), MiniLisp.AstName "missing"]) `shouldBe` Nothing

interpretSpec :: Spec
interpretSpec = describe "MiniLisp.interpret" $ do
    it "evaluates addition" $
        value (MiniLisp.interpret MiniLisp.contextNew "(+ 1 2 3)") `shouldBe` Just 6
    it "evaluates subtraction" $
        value (MiniLisp.interpret MiniLisp.contextNew "(- 10 3)") `shouldBe` Just 7
    it "evaluates multiplication" $
        value (MiniLisp.interpret MiniLisp.contextNew "(* 2 3 4)") `shouldBe` Just 24
    it "evaluates division" $
        value (MiniLisp.interpret MiniLisp.contextNew "(/ 8 2)") `shouldBe` Just 4
    it "evaluates multi-argument operators from left to right" $ do
        value (MiniLisp.interpret MiniLisp.contextNew "(- 10 3 2)") `shouldBe` Just 5
        value (MiniLisp.interpret MiniLisp.contextNew "(/ 8 2 2)") `shouldBe` Just 2
        value (MiniLisp.interpret MiniLisp.contextNew "(* (- 20 5 3) (/ 16 2 2))") `shouldBe` Just 48
    it "evaluates nested expressions" $ do
        value (MiniLisp.interpret MiniLisp.contextNew "(* (- 15 8) (/ 6 3))") `shouldBe` Just 14
        value (MiniLisp.interpret MiniLisp.contextNew "(+ (- (* 15 2) 8) (* (/ 6 3) 10))") `shouldBe` Just 42
    it "evaluates a single literal" $
        value (MiniLisp.interpret MiniLisp.contextNew "42") `shouldBe` Just 42
    it "reads names from the given context" $
        value (MiniLisp.interpret (MiniLisp.contextAdd "x" 10 MiniLisp.contextNew) "(+ x 5)") `shouldBe` Just 15
    it "returns the updated context with the value" $ do
        let result = MiniLisp.interpret MiniLisp.contextNew "(defvar x 3)"
        value result `shouldBe` Just 3
        bound "x" result `shouldBe` Just 3
    it "evaluates multiple expressions in one input" $
        value (MiniLisp.interpret MiniLisp.contextNew "(defvar x 3) (+ x 4)") `shouldBe` Just 7
    it "preserves definitions when the context is threaded" $
        (do (ctx, _) <- MiniLisp.interpret MiniLisp.contextNew "(defvar x 5)"
            (_, result) <- MiniLisp.interpret ctx "(* x 2)"
            pure result) `shouldBe` Just 10
    it "fails on empty input" $
        value (MiniLisp.interpret MiniLisp.contextNew "") `shouldBe` Nothing
    it "fails on whitespace only input" $
        value (MiniLisp.interpret MiniLisp.contextNew " \t\n ") `shouldBe` Nothing
    it "fails on invalid syntax" $ do
        value (MiniLisp.interpret MiniLisp.contextNew "(+ 1") `shouldBe` Nothing
        value (MiniLisp.interpret MiniLisp.contextNew ")") `shouldBe` Nothing
    it "fails on an unbound name" $
        value (MiniLisp.interpret MiniLisp.contextNew "x") `shouldBe` Nothing

main :: IO ()
main = hspec $ do
    parseSpec
    contextSpec
    executeSpec
    executeSeqSpec
    interpretSpec
