module MiniLisp
    ( Keyword(KeywordAdd, KeywordSub, KeywordMul, KeywordDiv)
    , Ast(AstExpr, AstLiteral)
    , parse
    , execute
    , interpret
    ) where

import Control.Applicative
import Text.Read

data Keyword =
    KeywordAdd |
    KeywordSub |
    KeywordMul |
    KeywordDiv

data Ast =
    AstExpr Keyword [Ast] |
    AstLiteral Double

parse :: String -> Maybe Ast
parse text = do
    (firstAst, _) <- parseExpr text
    Just firstAst

parseNext :: String -> Maybe (Ast, String)

parseNext (' ':rest) = parseNext rest
parseNext ('\n':rest) = parseNext rest
parseNext ('\t':rest) = parseNext rest

parseNext text = parseExpr text <|> parseLiteral text

parseExpr :: String -> Maybe (Ast, String)
parseExpr ('(':rest) = do
    (procText, argsText) <- parseSplit rest
    proc <- parseKeyword procText
    (args, restText) <- parseArgs argsText
    Just (AstExpr proc args, restText)
parseExpr _ = Nothing

parseKeyword :: String -> Maybe Keyword
parseKeyword "+" = Just KeywordAdd
parseKeyword "-" = Just KeywordSub
parseKeyword "*" = Just KeywordMul
parseKeyword "/" = Just KeywordDiv
parseKeyword _ = Nothing

parseArgs :: String -> Maybe ([Ast], String)
parseArgs "" = Nothing
parseArgs (')':rest) = Just ([], rest)
parseArgs text = do
    (firstAst, restAstsText) <- parseNext text
    (restAsts, restText) <- parseArgs restAstsText
    Just (firstAst:restAsts, restText)

parseLiteral :: String -> Maybe (Ast, String)
parseLiteral text = do
    (value, rest) <- parseSplit text
    literal <- readMaybe value
    Just (AstLiteral literal, rest)

parseSplit :: String -> Maybe (String, String)
parseSplit "" = Nothing
parseSplit (' ':rest) = Just ("", rest)
parseSplit ('\n':rest) = Just ("", rest)
parseSplit ('\t':rest) = Just ("", rest)
parseSplit ('(':rest) = Just ("", '(':rest)
parseSplit (')':rest) = Just ("", ')':rest)
parseSplit (c:rest) = do
    (valueText, restText) <- parseSplit rest
    Just (c:valueText, restText)

execute :: Ast -> Double
execute (AstLiteral literal) = literal
execute (AstExpr proc args) = executeEval proc args

executeEval :: Keyword -> [Ast] -> Double
executeEval KeywordAdd [] = 0
executeEval KeywordAdd (x:xs) = execute x + executeEval KeywordAdd xs
executeEval KeywordSub [] = 0
executeEval KeywordSub (x:xs) = execute x - executeEval KeywordSub xs
executeEval KeywordMul [] = 1
executeEval KeywordMul (x:xs) = execute x * executeEval KeywordMul xs
executeEval KeywordDiv [] = 1
executeEval KeywordDiv (x:xs) = execute x / executeEval KeywordDiv xs

interpret :: String -> Maybe Double
interpret text = do
    ast <- parse text
    Just (execute ast)

