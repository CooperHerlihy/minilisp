module MiniLisp.Parse (Ast(..), parse) where

import Control.Applicative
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

data ParseResult a = ParseErr | ParseOk a String

newtype Parser a = Parser { runParser :: String -> ParseResult a }

instance Functor Parser where
    fmap f = (>>= pure . f)

instance Applicative Parser where
    pure val = Parser $ \text -> ParseOk val text
    pf <*> pval = pf >>= (<$> pval)

instance Monad Parser where
    p >>= f = Parser $ \text -> case runParser p text of
        ParseOk val rest -> runParser (f val) rest
        ParseErr -> ParseErr

instance Alternative Parser where
    empty = Parser $ \_ -> ParseErr
    pl <|> pr = Parser $ \text -> case runParser pl text of
        ParseOk val rest-> ParseOk val rest
        ParseErr -> runParser pr text

parseEof :: Parser ()
parseEof =  Parser $ \text -> case text of
    "" -> ParseOk () ""
    _ -> ParseErr

parseChar :: (Char -> Bool) -> Parser Char
parseChar f = Parser $ \text -> case text of
    (c:rest) -> if (f c) then ParseOk c rest else ParseErr
    "" -> ParseErr

parseSpaces :: Parser String
parseSpaces = many (parseChar isSpace)

parseMatch :: String -> Parser String
parseMatch = traverse (parseChar . (==))

parseWord :: Parser String
parseWord = parseSpaces *> (some $ parseChar $ \c -> not (isSpace c) && c /= '(' && c /= ')')

parse :: String -> Maybe [Ast]
parse text = case runParser (many parseExpr
                         <* parseSpaces
                         <* parseEof) text of
    ParseOk asts _ -> Just asts
    ParseErr -> Nothing

parseExpr :: Parser Ast
parseExpr = parseFunction <|> parseLiteral <|> parseName

parseFunction :: Parser Ast
parseFunction = parseSpaces
      *> parseMatch "("
      *> (parseDefvar
         <|> parseAdd
         <|> parseSub
         <|> parseMul
         <|> parseDiv)
      <* parseSpaces
      <* parseMatch ")"

parseDefvar :: Parser Ast
parseDefvar = parseSpaces *> parseMatch "defvar" *> fmap AstDefvar parseWord <*> parseExpr

parseAdd :: Parser Ast
parseAdd = parseSpaces *> parseMatch "+" *> fmap AstAdd (many parseExpr)

parseSub :: Parser Ast
parseSub = parseSpaces *> parseMatch "-" *> fmap AstSub (many parseExpr)

parseMul :: Parser Ast
parseMul = parseSpaces *> parseMatch "*" *> fmap AstMul (many parseExpr)

parseDiv :: Parser Ast
parseDiv = parseSpaces *> parseMatch "/" *> fmap AstDiv (many parseExpr)

parseLiteral :: Parser Ast
parseLiteral = fmap AstLiteral (parseWord >>= maybe empty pure . readMaybe)

parseName :: Parser Ast
parseName = fmap AstName parseWord
