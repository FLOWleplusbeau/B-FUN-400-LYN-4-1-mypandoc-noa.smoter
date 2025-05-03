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
import Control.Applicative ((<|>), many, empty)
import Control.Monad (unless)

ws :: Parser ()
ws = skipSpaces

tok :: Char -> Parser Char
tok c = charP c <* ws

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
jsonString = charP '"' *> many jsonChar <* charP '"' <* ws

jsonKv :: String -> Parser a -> Parser a
jsonKv key parser = do
    k <- jsonString
    unless (k == key) empty
    _ <- colon
    res <- parser
    pure res

jsonDocument :: Parser Document
jsonDocument = ws *> lbrace *> do
    h <- jsonKv "header" jsonHeader
    _ <- comma
    b <- jsonKv "body" jsonBody
    _ <- rbrace
    eof
    pure $ Document h b

jsonHeader :: Parser Header
jsonHeader = lbrace *> do
    titleStr <- jsonKv "title" jsonString
    authorsStrMb <- Lib.optional (comma *> jsonKv "author" jsonString)
    dateStrMb <- Lib.optional (comma *> jsonKv "date" jsonString)
    _ <- rbrace
    pure Header { title = strToInline titleStr,
                  authors = fmap strToInline authorsStrMb,
                  date = dateStrMb }

jsonBody :: Parser [Block]
jsonBody = lbrack *> (jsonBlock 1 `sepBy` comma) <* rbrack

jsonBlock :: Int -> Parser Block
jsonBlock level = ws *> (jsonPara <|> jsonObjectBlock level
    <|> jsonSimpleInlineBlock) <* ws

jsonPara :: Parser Block
jsonPara = Para <$> jsonInlineContent

jsonInlineContent :: Parser [Inline]
jsonInlineContent = lbrack *> (jsonInline `sepBy` comma) <* rbrack

jsonSimpleInlineBlock :: Parser Block
jsonSimpleInlineBlock = Para . (:[]) <$> jsonObjectInline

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
    _ <- comma
    content <- jsonKv "content"
        (lbrack *> (jsonBlock (level + 1) `sepBy` comma) <* rbrack)
    _ <- rbrace
    let sectionTitle = if null titleStr
        then Nothing else Just (strToInline titleStr)
    pure $ Section level sectionTitle content

jsonCodeBlock :: Parser Block
jsonCodeBlock = do
    content <- jsonCodeBlockContent
    pure $ CodeBlock "" content

jsonCodeBlockContent :: Parser String
jsonCodeBlockContent = 
    (unlines <$> (lbrack *> (jsonString `sepBy` comma) <* rbrack)) <|>
    (unlines . map concat <$> (lbrack *>
        (jsonNestedStringList `sepBy` comma) <* rbrack))

jsonNestedStringList :: Parser [String]
jsonNestedStringList = jsonStringList

jsonStringList :: Parser [String]
jsonStringList = lbrack *> (jsonString `sepBy` comma) <* rbrack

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
jsonStringOrInlineList = 
    (strToInline <$> jsonString) <|> 
    jsonInlineContent <|>
    (do
        nestedInline <- jsonObjectInline
        pure [nestedInline])

jsonLink :: Parser Inline
jsonLink = lbrace *> do
    url <- jsonKv "url" jsonString
    _ <- comma
    content <- jsonKv "content"
        (lbrack *> (jsonInline `sepBy` comma) <* rbrack)
    _ <- rbrace
    pure $ Link content url

jsonImage :: Parser Inline
jsonImage = lbrace *> do
    url <- jsonKv "url" jsonString
    _ <- comma
    alt <- jsonKv "alt" (lbrack *> (jsonInline `sepBy` comma) <* rbrack)
    _ <- rbrace
    pure $ Image alt url
