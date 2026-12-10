module MiniLisp.Parse
    ( Ast(AstDefvar, AstAdd, AstSub, AstMul, AstDiv, AstName, AstLiteral)
    , parse
    ) where

import Control.Applicative ((<|>))
import Text.Read

data Ast =
    AstDefvar String Ast |
    AstAdd [Ast] |
    AstSub [Ast] |
    AstMul [Ast] |
    AstDiv [Ast] |
    AstLiteral Double |
    AstName String
    deriving (Eq, Show)

skipSpace :: String -> String
skipSpace (' ':rest) = skipSpace rest
skipSpace ('\n':rest) = skipSpace rest
skipSpace ('\t':rest) = skipSpace rest
skipSpace other = other

parse :: String -> Maybe [Ast]
parse text = case skipSpace text of
    "" -> Just []
    rest -> do
        (firstAst, restText) <- parseNext rest
        restAst <- parse restText
        Just (firstAst:restAst)

parseNext :: String -> Maybe (Ast, String)
parseNext text =
    parseFunction text <|>
    parseLiteral text <|>
    parseName text

parseFunction :: String -> Maybe (Ast, String)
parseFunction text = case skipSpace text of
    ('(':rest) -> 
        parseDefvar rest <|>
        parseAdd rest <|>
        parseSub rest <|>
        parseMul rest <|>
        parseDiv rest
    _ -> Nothing

parseDefvar :: String -> Maybe (Ast, String)
parseDefvar text = case skipSpace text of
    ('d':'e':'f':'v':'a':'r':rest) -> do
        (name, valText) <- parseWord rest
        (value, endText) <- parseNext valText
        restText <- parseEnd endText
        Just (AstDefvar name value, restText)
    _ -> Nothing

parseAdd :: String -> Maybe (Ast, String)
parseAdd text = case skipSpace text of
    ('+':rest) -> do
        (args, restText) <- parseArgs rest
        Just (AstAdd args, restText)
    _ -> Nothing

parseSub :: String -> Maybe (Ast, String)
parseSub text = case skipSpace text of
    ('-':rest) -> do
        (args, restText) <- parseArgs rest
        Just (AstSub args, restText)
    _ -> Nothing

parseMul :: String -> Maybe (Ast, String)
parseMul text = case skipSpace text of
    ('*':rest) -> do
        (args, restText) <- parseArgs rest
        Just (AstMul args, restText)
    _ -> Nothing

parseDiv :: String -> Maybe (Ast, String)
parseDiv text = case skipSpace text of
    ('/':rest) -> do
        (args, restText) <- parseArgs rest
        Just (AstDiv args, restText)
    _ -> Nothing

parseArgs :: String -> Maybe ([Ast], String)
parseArgs text = case skipSpace text of
    "" -> Nothing
    (')':rest) -> Just ([], rest)
    rest -> do
        (firstArg, restArgsText) <- parseNext rest
        (restArgs, restText) <- parseArgs restArgsText
        Just (firstArg:restArgs, restText)

parseEnd :: String -> Maybe (String)
parseEnd text = case skipSpace text of
    (')':rest) -> Just rest
    _ -> Nothing

parseLiteral :: String -> Maybe (Ast, String)
parseLiteral text = case skipSpace text of
    "" -> Nothing
    rest -> do
        (value, restText) <- parseWord rest
        literal <- readMaybe value
        Just (AstLiteral literal, restText)

parseName :: String -> Maybe (Ast, String)
parseName text = do
    (name, rest) <- parseWord text
    Just (AstName name, rest)

parseWord :: String -> Maybe (String, String)
parseWord text = case skipSpace text of
    "" -> Nothing
    ('(':_) -> Nothing
    (')':_) -> Nothing
    rest -> parseWordEnd rest

parseWordEnd :: String -> Maybe (String, String)
parseWordEnd "" = Just ("", "")
parseWordEnd text@(' ':_) = Just ("", text)
parseWordEnd text@('\n':_) = Just ("", text)
parseWordEnd text@('\t':_) = Just ("", text)
parseWordEnd text@('(':_) = Just ("", text)
parseWordEnd text@(')':_) = Just ("", text)
parseWordEnd (first:rest) = do
    (wordRest, textRest) <- parseWordEnd rest
    Just (first:wordRest, textRest)
