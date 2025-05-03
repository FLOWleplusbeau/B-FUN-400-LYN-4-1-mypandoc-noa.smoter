{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- JSON Parser
-}

module Parser.Json (jsonDocument) where

import Core.Ast
import Core.Library hiding (optional)
import qualified Core.Library as Lib (optional)
import Control.Applicative ((<|>), many, some, optional, empty, Alternative)
import Data.Char (isSpace)
import Control.Monad (unless)

ws :: Parser ()
ws = skipSpaces

tok :: Char -> Parser Char
tok c = charP c <* ws

lit :: String -> Parser String
lit s = stringP s <* ws

comma :: Parser Char
comma = tok ','

colon :: Parser Char
colon = tok ':'

lbrace :: Parser Char
lbrace = tok '{'

rbrace :: Parser Char
rbrace = tok '}'

lbrack :: Parser Char
lbrack = tok '['

rbrack :: Parser Char
rbrack = tok ']'

jsonEscapeSeq :: Parser Char
jsonEscapeSeq = ('"' <$ charP '"') <|>
                ('\\' <$ charP '\\') <|>
                ('/' <$ charP '/') <|>
                ('\b' <$ charP 'b') <|>
                ('\f' <$ charP 'f') <|>
                ('\n' <$ charP 'n') <|>
                ('\r' <$ charP 'r') <|>
                ('\t' <$ charP 't')

jsonChar :: Parser Char
jsonChar = (charP '\\' *> jsonEscapeSeq)
    <|> satisfy (\c -> c /= '"' && c /= '\\')

jsonString :: Parser String
jsonString = tok '"' *> many jsonChar <* charP '"' <* ws

jsonKv :: String -> Parser a -> Parser a
jsonKv key parser = do
    k <- jsonString
    unless (k == key) empty
    colon
    res <- parser
    pure res

jsonDocument :: Parser Document
jsonDocument = ws *> lbrace *> do
    h <- jsonKv "header" jsonHeader
    comma
    b <- jsonKv "body" jsonBody
    rbrace
    eof
    pure $ Document h b

jsonHeader :: Parser Header
jsonHeader = lbrace *> do
    titleStr <- jsonKv "title" jsonString
    authorsStrMb <- Lib.optional (comma *> jsonKv "author" jsonString)
    dateStrMb <- Lib.optional (comma *> jsonKv "date" jsonString)
    rbrace
    pure Header { title = strToInline titleStr,
                  authors = fmap strToInline authorsStrMb,
                  date = dateStrMb }

jsonBody :: Parser [Block]
jsonBody = lbrack *> (jsonBlock 1 `sepBy` comma) <* rbrack

jsonBlock :: Int -> Parser Block
jsonBlock level = ws *> (jsonPara <|> jsonObjectBlock level) <* ws

jsonPara :: Parser Block
jsonPara = Para <$> (lbrack *> (jsonInline `sepBy` comma) <* rbrack)

jsonObjectBlock :: Int -> Parser Block
jsonObjectBlock level = lbrace *> jsonObjectBlockContent level <* rbrace

jsonObjectBlockContent :: Int -> Parser Block
jsonObjectBlockContent level = do
    key <- jsonString <* colon
    case key of
        "section"   -> jsonSection level
        "codeblock" -> jsonCodeBlock
        "list"      -> jsonList level
        _           -> empty

jsonSection :: Int -> Parser Block
jsonSection level = lbrace *> do
    titleStr <- jsonKv "title" jsonString
    comma
    content <- jsonKv "content"
        (lbrack *> (jsonBlock (level + 1) `sepBy` comma) <* rbrack)
    rbrace
    let sectionTitle = if null titleStr
        then Nothing else Just (strToInline titleStr)
    pure $ Section (level + 1) sectionTitle content

jsonCodeBlock :: Parser Block
jsonCodeBlock = do
    -- Expects nested list like [["line1"], ["line2"]] or [["line1", "line2"]]
    -- For simplicity, we'll assume each inner list represents one line, possibly concatenated.
    nestedLines <- lbrack *> (jsonNestedStringList `sepBy` comma) <* rbrack
    let content = unlines $ map concat nestedLines
    pure $ CodeBlock "" content

-- Helper to parse a list of strings: ["str1", "str2"]
jsonStringList :: Parser [String]
jsonStringList = lbrack *> (jsonString `sepBy` comma) <* rbrack

-- Helper to parse the nested list structure: [ ["str1"], ["str2"] ]
jsonNestedStringList :: Parser [String]
jsonNestedStringList = jsonStringList

jsonList :: Int -> Parser Block
jsonList _level = do
    items <- lbrack *> (jsonListItem `sepBy` comma) <* rbrack
    pure $ BulletList 0 items

jsonListItem :: Parser [Block]
jsonListItem = do
    inlines <- lbrack *> (jsonInline `sepBy` comma) <* rbrack
    pure [Para inlines]

jsonInline :: Parser Inline
jsonInline = (Str <$> jsonString) <|> jsonObjectInline

jsonObjectInline :: Parser Inline
jsonObjectInline = lbrace *> jsonObjectInlineContent <* rbrace

parseInlineContent :: String -> Parser Inline
parseInlineContent key =
    case key of
        "bold"      -> Bold <$> jsonStringOrInlineList
        "italic"    -> Italic <$> jsonStringOrInlineList
        "underline" -> Underline <$> jsonStringOrInlineList
        "code"      -> CodeInline <$> jsonString
        "link"      -> jsonLink
        "image"     -> jsonImage
        "quote"     -> Quote <$> jsonStringOrInlineList
        _           -> empty

jsonObjectInlineContent :: Parser Inline
jsonObjectInlineContent = do
    key <- jsonString <* colon
    parseInlineContent key

jsonStringOrInlineList :: Parser [Inline]
jsonStringOrInlineList = strToInline <$> jsonString

jsonLink :: Parser Inline
jsonLink = lbrace *> do
    url <- jsonKv "url" jsonString
    comma
    content <- jsonKv "content"
        (lbrack *> (jsonInline `sepBy` comma) <* rbrack)
    rbrace
    pure $ Link content url

jsonImage :: Parser Inline
jsonImage = lbrace *> do
    url <- jsonKv "url" jsonString
    comma
    alt <- jsonKv "alt" (lbrack *> (jsonInline `sepBy` comma) <* rbrack)
    rbrace
    pure $ Image alt url
