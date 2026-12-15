{-# LANGUAGE OverloadedStrings #-}

module MiniLisp.Parse (Ast(..), parse) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

data Ast
    = AstLiteral Double
    | AstIdentifier Text
    | AstDefvar Text Ast
    | AstAdd [Ast]
    | AstSub [Ast]
    | AstMul [Ast]
    | AstDiv [Ast]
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
parseExpr = parseChoice [(parseMap AstLiteral parseLiteral),
                         (parseMap AstIdentifier parseIdentifier),
                         (parseExpect parseExprEnd $ parseConst parseFunction parseExprBegin)]

parseLiteral :: Parser Double
parseLiteral = parseConst (parseAndThen (\literal -> case TR.double literal of
        Left msg -> \_ -> ParseErr (T.pack msg)
        Right (val, leftover)
            | T.null leftover -> ParseOk val
            | otherwise -> \_ -> ParseErr ("Floating point literal \"" <> literal <> "\" contains extra characters\n"))
        (parseWhile isLiteralLegalChar)
    ) parseRemoveWhitespace

parseIdentifier :: Parser Text
parseIdentifier = parseConst (parseAndThen (\c -> parseMap (T.cons c) (parseWhile isIdentifierLegalChar)) (parseIf isIdentifierLegalFirstChar)) parseRemoveWhitespace

parseFunction :: Parser Ast
parseFunction = parseAndThen (\identifier -> case identifier of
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

parseEof :: Parser ()
parseEof = parseConst parseEmpty parseRemoveWhitespace

parseRemoveWhitespace :: Parser ()
parseRemoveWhitespace = ParseOk () . (T.dropWhile isWhitespaceChar)

isWhitespaceChar :: Char -> Bool
isWhitespaceChar ' ' = True
isWhitespaceChar '\n' = True
isWhitespaceChar '\t' = True
isWhitespaceChar '\r' = True
isWhitespaceChar '\v' = True
isWhitespaceChar '\f' = True
isWhitespaceChar _ = False

isLiteralLegalChar :: Char -> Bool
isLiteralLegalChar '0' = True
isLiteralLegalChar '1' = True
isLiteralLegalChar '2' = True
isLiteralLegalChar '3' = True
isLiteralLegalChar '4' = True
isLiteralLegalChar '5' = True
isLiteralLegalChar '6' = True
isLiteralLegalChar '7' = True
isLiteralLegalChar '8' = True
isLiteralLegalChar '9' = True
isLiteralLegalChar '.' = True
isLiteralLegalChar '+' = True
isLiteralLegalChar '-' = True
isLiteralLegalChar 'e' = True
isLiteralLegalChar _ = False

isIdentifierLegalChar :: Char -> Bool
isIdentifierLegalChar '(' = False
isIdentifierLegalChar ')' = False
isIdentifierLegalChar other = not (isWhitespaceChar other)

isIdentifierLegalFirstChar :: Char -> Bool
isIdentifierLegalFirstChar '0' = False
isIdentifierLegalFirstChar '1' = False
isIdentifierLegalFirstChar '2' = False
isIdentifierLegalFirstChar '3' = False
isIdentifierLegalFirstChar '4' = False
isIdentifierLegalFirstChar '5' = False
isIdentifierLegalFirstChar '6' = False
isIdentifierLegalFirstChar '7' = False
isIdentifierLegalFirstChar '8' = False
isIdentifierLegalFirstChar '9' = False
isIdentifierLegalFirstChar other = isIdentifierLegalChar other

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
