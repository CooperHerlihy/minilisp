{-# LANGUAGE OverloadedStrings #-}

module MiniLisp.Parse (Ast(..), parse) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

data Ast =
    AstDefvar Text Ast |
    AstAdd [Ast] |
    AstSub [Ast] |
    AstMul [Ast] |
    AstDiv [Ast] |
    AstLiteral Double |
    AstIdentifier Text
    deriving (Eq, Show)

data ParseResult a = ParseErr Text | ParseOk a Text

type Parser a = (Text -> ParseResult a )

parse :: Text -> Either Text [Ast]
parse text = case p text of
    ParseErr msg -> Left msg
    ParseOk asts _ -> Right asts
    where
    p = parseExpect parseEof (parseSome parseExpr)

parseExpr :: Parser Ast
parseExpr = parseChoice [(parseConst parseFunction parseExprBegin),
                         (parseMap AstLiteral parseLiteral),
                         (parseMap AstIdentifier parseIdentifier)]

parseFunction :: Parser Ast
parseFunction = parseExpect parseExprEnd $ parseAndThen (\identifier -> case identifier of
        "defvar" -> parseApply (parseMap AstDefvar parseIdentifier) parseExpr
        "+" -> parseMap (AstAdd) (parseMany parseExpr)
        "-" -> parseMap (AstSub) (parseMany parseExpr)
        "*" -> parseMap (AstMul) (parseMany parseExpr)
        "/" -> parseMap (AstDiv) (parseMany parseExpr)
        other -> \_ -> ParseErr $ "Undefined function \"" <> other <> "\"\n"
    ) parseIdentifier

parseExprBegin :: Parser Char
parseExprBegin = parseConst (parseChar '(') parseRemoveWhitespace

parseExprEnd :: Parser Char
parseExprEnd = parseConst (parseChar ')') parseRemoveWhitespace

parseLiteral :: Parser Double
parseLiteral = parseConst (parseAndThen (readLiteral) parseIdentifier) parseRemoveWhitespace
    where
    readLiteral identifier = \text -> case TR.double identifier of
        Left msg -> ParseErr (T.pack msg)
        Right (val, leftover)
            | T.null leftover -> ParseOk val text
            | otherwise -> ParseErr ("Floating point literal \" contains")

parseIdentifier :: Parser Text
parseIdentifier = parseConst (parseWhile isIdentifierLegalChar) parseRemoveWhitespace

isIdentifierLegalChar :: Char -> Bool
isIdentifierLegalChar ' ' = False
isIdentifierLegalChar '\n' = False
isIdentifierLegalChar '\t' = False
isIdentifierLegalChar '\r' = False
isIdentifierLegalChar '\v' = False
isIdentifierLegalChar '\f' = False
isIdentifierLegalChar '(' = False
isIdentifierLegalChar ')' = False
isIdentifierLegalChar _ = True

parseEof :: Parser ()
parseEof = parseConst parseEmpty parseRemoveWhitespace

parseRemoveWhitespace :: Parser ()
parseRemoveWhitespace text = ParseOk () $ T.dropWhile isWhitespaceChar text

isWhitespaceChar :: Char -> Bool
isWhitespaceChar ' ' = True
isWhitespaceChar '\n' = True
isWhitespaceChar '\t' = True
isWhitespaceChar '\r' = True
isWhitespaceChar '\v' = True
isWhitespaceChar '\f' = True
isWhitespaceChar _ = False

parseString :: Text -> Parser Text
parseString str text = case T.stripPrefix str text of
    Just rest -> ParseOk str rest
    Nothing -> ParseErr ("Expected string \"" <> str <> "\", found \"" <> (T.takeWhile (/= '\n') text) <> "\"\n")

parseChar :: Char -> Parser Char
parseChar c text = case T.uncons text of
    Nothing -> ParseErr "Expected char, found empty string\n"
    Just (first, rest) -> if first == c
        then ParseOk c rest
        else ParseErr ("Expected character \"" <> T.singleton c <> "\", found \"" <> T.singleton first <> "\"\n")

parseEmpty :: Parser ()
parseEmpty text = if T.null text
    then ParseOk() ""
    else ParseErr ("Expected empty string, found: \"" <> (T.takeWhile (/= '\n') text) <> "\"\n")

parseIf :: (Char -> Bool) -> Parser Char
parseIf f text = case T.uncons text of
    Nothing -> ParseErr "Expected char, found empty string\n"
    Just (c, rest) -> if f c
        then ParseOk c rest
        else ParseErr ("Expected character to satisfy constraint, found \"" <> T.singleton c <> "\"\n")

parseWhile :: (Char -> Bool) -> Parser Text
parseWhile f text = case T.span f text of
    ("", _) -> ParseErr "Expected characters to satisfy constraint, none did\n"
    (val, rest) -> ParseOk val rest

parseChoice :: [Parser a] -> Parser a
parseChoice [] = \_ -> ParseErr "No choice could be satisfied"
parseChoice (first:rest) = parseOr (parseChoice rest) first

parseDefault :: a -> Parser a -> Parser a
parseDefault def = parseOr $ \text -> ParseOk def text

parseOr :: Parser a -> Parser a -> Parser a
parseOr palt pfirst text = case pfirst text of
    ParseErr _ -> palt text
    ParseOk ok rest -> ParseOk ok rest

parseMany :: Parser a -> Parser [a]
parseMany p = parseDefault [] (parseSome p)

parseSome :: Parser a -> Parser [a]
parseSome p = parseAndThen (\val -> parseMap (val:) (parseMany p)) p

parseExpect :: Parser a -> Parser b -> Parser b
parseExpect p = parseAndThen (\val -> parseMap (const val) p)

parseConst :: Parser a -> Parser b -> Parser a
parseConst p = parseAndThen (const p)

parseMap :: (a -> b) -> Parser a -> Parser b
parseMap f = parseAndThen (ParseOk . f)

parseApply :: Parser (a -> b) -> Parser a -> Parser b
parseApply pf pa = parseAndThen (\f -> parseMap f pa) pf

parseAndThen :: (a -> Parser b) -> Parser a -> Parser b
parseAndThen f pa text = case pa text of
    ParseErr msg -> ParseErr msg
    ParseOk a rest -> f a rest

parseErr :: Text -> Parser a -> Parser a
parseErr nextMsg p text = case p text of
    ParseErr firstMsg -> ParseErr (nextMsg <> firstMsg)
    ParseOk val rest -> ParseOk val rest
