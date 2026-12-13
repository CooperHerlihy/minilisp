module MiniLisp.Parse (Ast(..), parse) where

import Control.Applicative
import Data.List (stripPrefix)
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

instance Monad Parser where
    p >>= f = Parser $ \text -> case runParser p text of
        ParseOk val rest -> runParser (f val) rest
        ParseErr -> ParseErr

instance Functor Parser where
    fmap f p = p >>= (\val -> Parser $ ParseOk (f val))

instance Applicative Parser where
    pure val = Parser $ \text -> ParseOk val text
    pf <*> pval = pf >>= (\f -> pval >>= (\val -> Parser $ ParseOk (f val)))

instance Alternative Parser where
    empty = Parser $ \_ -> ParseErr
    pl <|> pr = Parser $ \text -> case runParser pl text of
        ParseOk val rest-> ParseOk val rest
        ParseErr -> runParser pr text

parseEof :: Parser ()
parseEof =  Parser $ \text -> case text of
    "" -> ParseOk () ""
    _ -> ParseErr

parseSpaces :: Parser ()
parseSpaces = Parser $ \text -> ParseOk () (dropWhile isSpace text)

parseChar :: (Char -> Bool) -> Parser Char
parseChar f = Parser $ \text -> case text of
    "" -> ParseErr
    (c:rest) -> if (f c) then ParseOk c rest else ParseErr

parseMatch :: String -> Parser String
parseMatch match = Parser $ \text -> case stripPrefix match text of
    Just rest -> ParseOk match rest
    Nothing -> ParseErr

parse :: String -> Maybe [Ast]
parse text = case runParser (many parseExpr
                          <* parseSpaces
                          <* parseEof) text of
    ParseOk asts _ -> Just asts
    ParseErr -> Nothing

parseExpr :: Parser Ast
parseExpr = parseFunction <|> parseLiteral <|> parseName

parseWord :: Parser String
parseWord = parseSpaces *> (some $ parseChar $ \c -> not (isSpace c) && c /= '(' && c /= ')')

parseFunction :: Parser Ast
parseFunction = parseSpaces
      *> (parseMatch "(")
      *> (parseDefvar
         <|> parseAdd
         <|> parseSub
         <|> parseMul
         <|> parseDiv)
      <* parseSpaces
      <* (parseMatch ")")

parseDefvar :: Parser Ast
parseDefvar = fmap (uncurry AstDefvar) $ parseSpaces *> (parseMatch "defvar") *> ((,) <$> parseWord <*> parseExpr)

parseAdd :: Parser Ast
parseAdd = fmap AstAdd $ parseSpaces *> (parseMatch "+") *> (many parseExpr)

parseSub :: Parser Ast
parseSub = fmap AstSub $ parseSpaces *> (parseMatch "-") *> (many parseExpr)

parseMul :: Parser Ast
parseMul = fmap AstMul $ parseSpaces *> (parseMatch "*") *> (many parseExpr)

parseDiv :: Parser Ast
parseDiv = fmap AstDiv $ parseSpaces *> (parseMatch "/") *> (many parseExpr)

parseLiteral :: Parser Ast
parseLiteral = fmap AstLiteral (parseWord >>= maybe empty pure . readMaybe)

parseName :: Parser Ast
parseName = parseWord >>= maybe empty pure . (\name -> if name == "" then Nothing else Just (AstName name))
