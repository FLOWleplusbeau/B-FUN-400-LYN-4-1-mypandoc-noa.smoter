{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- JSON Parser
-}

module Parser.Json (jsonDocument) where

import Core.Ast
import Core.Library hiding (optional) -- Hide Core.Library.optional to avoid ambiguity
import qualified Core.Library as Lib (optional) -- Import it qualified
import Control.Applicative ((<|>), many, some, optional, empty, Alternative)
import Data.Char (isSpace)
import Control.Monad (unless) -- Import unless

----------------------------------------------------------------
-- JSON Primitive Parsers
----------------------------------------------------------------

-- | Skip JSON whitespace (spaces, tabs, newlines, carriage returns).
ws :: Parser ()
ws = skipSpaces -- Core.Library's skipSpaces handles space, tab, \n, \r

-- | Parse a specific character followed by whitespace.
tok :: Char -> Parser Char
tok c = charP c <* ws

-- | Parse a specific string followed by whitespace.
lit :: String -> Parser String
lit s = stringP s <* ws

-- | Parse a comma followed by whitespace.
comma :: Parser Char
comma = tok ','

-- | Parse a colon followed by whitespace.
colon :: Parser Char
colon = tok ':'

-- | Parse an opening brace followed by whitespace.
lbrace :: Parser Char
lbrace = tok '{'

-- | Parse a closing brace followed by whitespace.
rbrace :: Parser Char
rbrace = tok '}'

-- | Parse an opening bracket followed by whitespace.
lbrack :: Parser Char
lbrack = tok '['

-- | Parse a closing bracket followed by whitespace.
rbrack :: Parser Char
rbrack = tok ']'

-- | Parse a JSON string, handling basic escape sequences.
jsonString :: Parser String
jsonString = tok '"' *> many jsonChar <* charP '"' <* ws -- Consume trailing quote before ws
  where
    jsonChar = (charP '\\' *> escapeSeq) <|> satisfy (\c -> c /= '"' && c /= '\\')
    escapeSeq = ('"' <$ charP '"') <|>
                ('\\' <$ charP '\\') <|>
                ('/' <$ charP '/') <|>
                ('\b' <$ charP 'b') <|> -- Use \b for backspace
                ('\f' <$ charP 'f') <|> -- Use \f for form feed
                ('\n' <$ charP 'n') <|>
                ('\r' <$ charP 'r') <|>
                ('\t' <$ charP 't')
                -- Unicode escapes \uXXXX are not handled

-- | Helper to parse a JSON key-value pair: "key": value
jsonKv :: String -> Parser a -> Parser a
jsonKv key parser = do
    k <- jsonString -- Consumes "key" and trailing whitespace
    unless (k == key) empty -- Fail if key doesn't match
    colon -- Consumes : and trailing whitespace
    res <- parser -- Value parser consumes its own whitespace
    pure res

----------------------------------------------------------------
-- JSON Structure Parsers (Document, Header, Body)
----------------------------------------------------------------

-- | Parse a complete JSON document into a Document AST.
jsonDocument :: Parser Document
jsonDocument = ws *> lbrace *> do
    h <- jsonKv "header" jsonHeader
    comma
    b <- jsonKv "body" jsonBody
    rbrace
    eof -- Ensure the entire input is consumed
    pure $ Document h b

-- | Parse the JSON header object into a Header AST.
jsonHeader :: Parser Header
jsonHeader = lbrace *> do
    titleStr <- jsonKv "title" jsonString
    authorsStrMb <- Lib.optional (comma *> jsonKv "author" jsonString)
    dateStrMb <- Lib.optional (comma *> jsonKv "date" jsonString)
    rbrace
    pure Header { title = strToInline titleStr,
                  authors = fmap strToInline authorsStrMb,
                  date = dateStrMb }

-- | Parse the JSON body array into a list of Block AST elements.
jsonBody :: Parser [Block]
jsonBody = lbrack *> (jsonBlock 1 `sepBy` comma) <* rbrack -- Start top-level sections at level 1

----------------------------------------------------------------
-- JSON Block Parsers (Paragraph, Section, CodeBlock, List)
----------------------------------------------------------------

-- | Parse a JSON block element (either a Paragraph array or an object block).
jsonBlock :: Int -> Parser Block
jsonBlock level = ws *> (jsonPara <|> jsonObjectBlock level) <* ws

-- | Parse a JSON paragraph, represented as an array of Inline elements.
jsonPara :: Parser Block
jsonPara = Para <$> (lbrack *> (jsonInline `sepBy` comma) <* rbrack)

-- | Parse a JSON object representing a Block (Section, CodeBlock, List).
jsonObjectBlock :: Int -> Parser Block
jsonObjectBlock level = lbrace *> jsonObjectBlockContent level <* rbrace

-- | Dispatcher for JSON object blocks based on the key ("section", "codeblock", "list").
jsonObjectBlockContent :: Int -> Parser Block
jsonObjectBlockContent level = do
    key <- jsonString <* colon
    case key of
        "section"   -> jsonSection level
        "codeblock" -> jsonCodeBlock
        "list"      -> jsonList level
        _           -> empty -- Unknown block type

-- | Parse a JSON section object.
jsonSection :: Int -> Parser Block
jsonSection level = lbrace *> do
    titleStr <- jsonKv "title" jsonString
    comma
    -- Recursively parse content blocks, incrementing the section level
    content <- jsonKv "content" (lbrack *> (jsonBlock (level + 1) `sepBy` comma) <* rbrack)
    rbrace
    let sectionTitle = if null titleStr then Nothing else Just (strToInline titleStr)
    pure $ Section (level + 1) sectionTitle content

-- | Parse a JSON codeblock object (expects content as an array of strings).
jsonCodeBlock :: Parser Block
jsonCodeBlock = do -- Assumes "codeblock": has been consumed
    contentLines <- lbrack *> (jsonString `sepBy` comma) <* rbrack
    pure $ CodeBlock "" (unlines contentLines) -- Language attribute not present in example JSON

-- | Parse a JSON list object.
jsonList :: Int -> Parser Block
jsonList _level = do -- Level is not used for JSON lists, but kept for consistency
    items <- lbrack *> (jsonListItem `sepBy` comma) <* rbrack
    pure $ BulletList 0 items -- Use fixed level 0 for BulletList AST

-- | Parse a single item within a JSON list. Assumes items are arrays of inlines.
jsonListItem :: Parser [Block] -- Returns [[Block]] to match BulletList AST
jsonListItem = do
    inlines <- lbrack *> (jsonInline `sepBy` comma) <* rbrack
    pure [Para inlines] -- Wrap the parsed inlines in a Para block

----------------------------------------------------------------
-- JSON Inline Parsers (String, Bold, Italic, Code, Link, Image, etc.)
----------------------------------------------------------------

-- | Parse a JSON inline element (either a plain string or an object).
jsonInline :: Parser Inline
jsonInline = (Str <$> jsonString) <|> jsonObjectInline

-- | Parse a JSON object representing an Inline element.
jsonObjectInline :: Parser Inline
jsonObjectInline = lbrace *> jsonObjectInlineContent

-- | Dispatcher for JSON object inlines based on the key ("bold", "italic", etc.).
jsonObjectInlineContent :: Parser Inline
jsonObjectInlineContent = do
    key <- jsonString <* colon
    res <- case key of
        "bold"      -> Bold <$> jsonStringOrInlineList
        "italic"    -> Italic <$> jsonStringOrInlineList
        "underline" -> Underline <$> jsonStringOrInlineList -- Assuming format like "underline": "text"
        "code"      -> CodeInline <$> jsonString -- Code content is just string "code": "text"
        "link"      -> jsonLink -- Handles nested structure {"link": { ... }}
        "image"     -> jsonImage -- Handles nested structure {"image": { ... }}
        "quote"     -> Quote <$> jsonStringOrInlineList -- Assuming format like "quote": "text"
        _           -> empty -- Unknown inline type
    rbrace -- Consume the closing brace for the inline object e.g., {"bold": ...}
    pure res

-- | Helper for simple inline elements like bold/italic, parsing "key": "value" into [Str "value"].
jsonStringOrInlineList :: Parser [Inline]
jsonStringOrInlineList = strToInline <$> jsonString

-- | Parse a JSON link object with "url" and "content" fields.
jsonLink :: Parser Inline
jsonLink = lbrace *> do -- Consumes inner { of {"url": ..., "content": ...}
    url <- jsonKv "url" jsonString
    comma
    content <- jsonKv "content" (lbrack *> (jsonInline `sepBy` comma) <* rbrack)
    rbrace -- Consumes inner }
    pure $ Link content url

-- | Parse a JSON image object with "url" and "alt" fields.
jsonImage :: Parser Inline
jsonImage = lbrace *> do -- Consumes inner { of {"url": ..., "alt": ...}
    url <- jsonKv "url" jsonString
    comma
    alt <- jsonKv "alt" (lbrack *> (jsonInline `sepBy` comma) <* rbrack)
    rbrace -- Consumes inner }
    pure $ Image alt url
