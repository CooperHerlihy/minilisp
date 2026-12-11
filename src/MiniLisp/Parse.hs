module MiniLisp.Parse
    ( Ast(AstDefvar, AstAdd, AstSub, AstMul, AstDiv, AstName, AstLiteral)
    , parse
    ) where

import Data.Function ((&))
import Data.Char (isSpace)
import Text.Read (readMaybe)

data Ast =
    AstDefvar String Ast |
    AstAdd [Ast] |
    AstSub [Ast] |
    AstMul [Ast] |
    AstDiv [Ast] |
    AstLiteral Double |
    AstName String
    deriving (Eq, Show)

data ParseData a = ParseErr | ParseOk a String

parse :: String -> Maybe [Ast]
parse text = case parseInternal text of
    ParseErr -> Nothing
    ParseOk asts _ -> Just asts
    where
    parseInternal = parseMany parseExpr
                  & parseExpect parseSpaces
                  & parseExpect parseEof

parseExpr :: Parser Ast
parseExpr = parseFunction
  & parseOr parseLiteral
  & parseOr parseName

parseWord :: Parser String
parseWord = parseSpaces
          & parseThen (parseMany (parseChar (\c -> not (isSpace c) && c /= '(' && c /= ')')))

parseFunction :: Parser Ast
parseFunction = parseSpaces
      & parseExpect (parseMatch "(")
      & parseThen (parseDefvar
         & parseOr parseAdd
         & parseOr parseSub
         & parseOr parseMul
         & parseOr parseDiv)
      & parseExpect parseSpaces
      & parseExpect (parseMatch ")")

parseDefvar :: Parser Ast
parseDefvar = parseSpaces
            & parseThen (parseMatch "defvar")
            & parseThen (parseWord & parseAnd parseExpr)
            & parseMap (\(name, ast) -> AstDefvar name ast)

parseAdd :: Parser Ast
parseAdd = parseSpaces
         & parseThen (parseMatch "+")
         & parseThen (parseMany parseExpr)
         & parseMap (\asts -> AstAdd asts)

parseSub :: Parser Ast
parseSub = parseSpaces
         & parseThen (parseMatch "-")
         & parseThen (parseMany parseExpr)
         & parseMap (\asts -> AstSub asts)

parseMul :: Parser Ast
parseMul = parseSpaces
         & parseThen (parseMatch "*")
         & parseThen (parseMany parseExpr)
         & parseMap (\asts -> AstMul asts)

parseDiv :: Parser Ast
parseDiv = parseSpaces
         & parseThen (parseMatch "/")
         & parseThen (parseMany parseExpr)
         & parseMap (\asts -> AstDiv asts)

parseLiteral :: Parser Ast
parseLiteral = parseSpaces
             & parseThen parseWord
             & parseMapMaybe (\str -> readMaybe str)
             & parseMap (\val -> AstLiteral val)

parseName :: Parser Ast
parseName = parseWord
          & parseMapMaybe (\name -> if name == "" then Nothing else Just (AstName name))

type Parser a = String -> ParseData a

parseMap :: (a -> b) -> Parser a -> Parser b
parseMap f p text = case p text of
    ParseOk val rest -> ParseOk (f val) rest
    ParseErr -> ParseErr

parseMapMaybe :: (a -> Maybe b) -> Parser a -> Parser b
parseMapMaybe f p text = case p text of
    ParseOk val rest -> case f val of
        Just ret -> ParseOk ret rest
        Nothing -> ParseErr
    ParseErr -> ParseErr

parseThen :: Parser b -> Parser a -> Parser b
parseThen next first text = case first text of
    ParseOk _ firstText -> next firstText
    ParseErr -> ParseErr

parseExpect :: Parser b -> Parser a -> Parser a
parseExpect next first text = case first text of
    ParseOk val firstText -> parseMap (\_ -> val) next firstText
    ParseErr -> ParseErr

parseAnd :: Parser b -> Parser a -> Parser (a, b)
parseAnd second first text = case first text of
    ParseOk firstVal firstText -> parseMap (\secondVal -> (firstVal, secondVal)) second firstText
    ParseErr -> ParseErr

parseOr :: Parser a -> Parser a -> Parser a
parseOr next first text = case first text of
    ParseOk a rest -> ParseOk a rest
    ParseErr -> next text

parseMany :: Parser a -> Parser [a]
parseMany p text = case p text of
    ParseOk first restText -> parseMap (\rest -> first:rest) (parseMany p) restText
    ParseErr -> ParseOk [] text

parseEof :: Parser ()
parseEof text = case text of
    "" -> ParseOk () ""
    _ -> ParseErr

parseSpaces :: Parser ()
parseSpaces text = ParseOk () (dropWhile isSpace text)

parseChar :: (Char -> Bool) -> Parser Char
parseChar f text = case text of
    "" -> ParseErr
    c:rest
        | f c -> ParseOk c rest
        | otherwise -> ParseErr

parseMatch :: String -> Parser String
parseMatch match@(firstMatch:restMatch) (firstChar:restChars)
    | firstChar == firstMatch = parseMap (\_ -> match) (parseMatch restMatch) restChars
    | otherwise = ParseErr
parseMatch "" rest = ParseOk "" rest
parseMatch _ "" = ParseErr
