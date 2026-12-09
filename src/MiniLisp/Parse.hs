module MiniLisp.Parse
    ( Ast(AstDefvar, AstAdd, AstSub, AstMul, AstDiv, AstName, AstLiteral)
    , parse
    ) where

import Control.Applicative
import Text.Read

data Ast =
    AstDefvar String Ast |
    AstAdd [Ast] |
    AstSub [Ast] |
    AstMul [Ast] |
    AstDiv [Ast] |
    AstLiteral Double |
    AstName String

parse :: String -> Maybe [Ast]
parse "" = Just []
parse (' ':rest) = parse rest
parse ('\n':rest) = parse rest
parse ('\t':rest) = parse rest
parse text = do
    (firstAst, restText) <- parseNext text
    restAst <- parse restText
    Just (firstAst:restAst)

parseNext :: String -> Maybe (Ast, String)
parseNext text =
    parseFunction text <|>
    parseLiteral text <|>
    parseName text

parseFunction :: String -> Maybe (Ast, String)
parseFunction (' ':rest) = parseFunction rest
parseFunction ('\n':rest) = parseFunction rest
parseFunction ('\t':rest) = parseFunction rest
parseFunction ('(':rest) =
    parseDefvar rest <|>
    parseAdd rest <|>
    parseSub rest <|>
    parseMul rest <|>
    parseDiv rest
parseFunction _ = Nothing

parseDefvar :: String -> Maybe (Ast, String)
parseDefvar (' ':rest) = parseDefvar rest
parseDefvar ('\n':rest) = parseDefvar rest
parseDefvar ('\t':rest) = parseDefvar rest
parseDefvar ('d':'e':'f':'v':'a':'r':rest) = do
    (name, valText) <- parseWord rest
    (value, endText) <- parseNext valText
    restText <- parseEnd endText
    Just (AstDefvar name value, restText)
parseDefvar _ = Nothing

parseAdd :: String -> Maybe (Ast, String)
parseAdd (' ':rest) = parseAdd rest
parseAdd ('\n':rest) = parseAdd rest
parseAdd ('\t':rest) = parseAdd rest
parseAdd ('+':rest) = do
    (args, restText) <- parseArgs rest
    Just (AstAdd args, restText)
parseAdd _ = Nothing

parseSub :: String -> Maybe (Ast, String)
parseSub (' ':rest) = parseSub rest
parseSub ('\n':rest) = parseSub rest
parseSub ('\t':rest) = parseSub rest
parseSub ('-':rest) = do
    (args, restText) <- parseArgs rest
    Just (AstSub args, restText)
parseSub _ = Nothing

parseMul :: String -> Maybe (Ast, String)
parseMul (' ':rest) = parseMul rest
parseMul ('\n':rest) = parseMul rest
parseMul ('\t':rest) = parseMul rest
parseMul ('*':rest) = do
    (args, restText) <- parseArgs rest
    Just (AstMul args, restText)
parseMul _ = Nothing

parseDiv :: String -> Maybe (Ast, String)
parseDiv (' ':rest) = parseDiv rest
parseDiv ('\n':rest) = parseDiv rest
parseDiv ('\t':rest) = parseDiv rest
parseDiv ('/':rest) = do
    (args, restText) <- parseArgs rest
    Just (AstDiv args, restText)
parseDiv _ = Nothing

parseArgs :: String -> Maybe ([Ast], String)
parseArgs "" = Nothing
parseArgs (' ':rest) = parseArgs rest
parseArgs ('\n':rest) = parseArgs rest
parseArgs ('\t':rest) = parseArgs rest
parseArgs (')':rest) = Just ([], rest)
parseArgs text = do
    (firstArg, restAstsText) <- parseNext text
    (restArgs, restText) <- parseArgs restAstsText
    Just (firstArg:restArgs, restText)

parseEnd :: String -> Maybe (String)
parseEnd (' ':rest) = parseEnd rest
parseEnd ('\n':rest) = parseEnd rest
parseEnd ('\t':rest) = parseEnd rest
parseEnd (')':rest) = Just rest
parseEnd _ = Nothing

parseLiteral :: String -> Maybe (Ast, String)
parseLiteral "" = Nothing
parseLiteral (' ':rest) = parseLiteral rest
parseLiteral ('\n':rest) = parseLiteral rest
parseLiteral ('\t':rest) = parseLiteral rest
parseLiteral text = do
    (value, rest) <- parseWord text
    literal <- readMaybe value
    Just (AstLiteral literal, rest)

parseName :: String -> Maybe (Ast, String)
parseName (' ':rest) = parseName rest
parseName ('\n':rest) = parseName rest
parseName ('\t':rest) = parseName rest
parseName text = do
    (name, rest) <- parseWord text
    if name == ""
        then Nothing
        else Just (AstName name, rest)

parseWord :: String -> Maybe (String, String)
parseWord "" = Nothing
parseWord ('(':_) = Nothing
parseWord (')':_) = Nothing
parseWord (' ':rest) = parseWord rest
parseWord ('\n':rest) = parseWord rest
parseWord ('\t':rest) = parseWord rest
parseWord text = parseWordEnd text

parseWordEnd :: String -> Maybe (String, String)
parseWordEnd text@("") = Just ("", text)
parseWordEnd text@('(':_) = Just ("", text)
parseWordEnd text@(')':_) = Just ("", text)
parseWordEnd text@(' ':_) = Just ("", text)
parseWordEnd text@('\n':_) = Just ("", text)
parseWordEnd text@('\t':_) = Just ("", text)
parseWordEnd (first:rest) = do
    (wordRest, textRest) <- parseWordEnd rest
    Just (first:wordRest, textRest)
