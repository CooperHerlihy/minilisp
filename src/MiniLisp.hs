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
    proc <- parseKeyword procText
    (args, restText) <- parseArgs argsText
    Just (AstExpr proc args, restText)
    where
    (procText, argsText) = parseSplit rest
parseExpr _ = Nothing

parseSplit :: String -> (String, String)
parseSplit "" = ([], [])
parseSplit (' ':rest) = ([], rest)
parseSplit ('\n':rest) = ([], rest)
parseSplit ('\t':rest) = ([], rest)
parseSplit ('(':rest) = ([], '(':rest)
parseSplit (')':rest) = ([], ')':rest)
parseSplit (c:rest) = (c:valueText, restText)
    where
    (valueText, restText) = parseSplit rest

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
    literal <- readMaybe value
    Just (AstLiteral literal, rest)
    where
    (value, rest) = parseSplit text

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

