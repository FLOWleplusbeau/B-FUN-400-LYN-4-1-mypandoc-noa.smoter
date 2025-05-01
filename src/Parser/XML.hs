{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- XML - XML specific parsing
-}

module Parser.XML
  ( xmlHeader
  , xmlBlocks
  , xmlDocument
  ) where

import Core.Ast
import Core.Library

import Control.Applicative ((<|>), many, some)
import Data.Char (isSpace)

----------------------------------------------------------------
-- XML Header Parsing
----------------------------------------------------------------

xmlDocument :: Parser Document
xmlDocument = do
  skipSpaces
  _ <- openTag "document"
  skipSpaces
  header <- xmlHeader
  skipSpaces
  blocks <- xmlBlocks
  skipSpaces
  _ <- closeTag "document"
  pure $ Document header blocks

-- Fonction auxiliaire pour construire un Header à partir des attributs
mkHeader :: [(String, String)] -> Header
mkHeader attrs = Header {
  title = maybe [] strToInline (lookup "title" attrs),
  authors = fmap strToInline (lookup "author" attrs),
  date = lookup "date" attrs
}

xmlHeader :: Parser Header
xmlHeader = do
  skipSpaces
  attrs <- openTag "header"
  skipSpaces
  _ <- closeTag "header"
  pure $ mkHeader attrs

----------------------------------------------------------------
-- XML Block Parsing
----------------------------------------------------------------

xmlBlocks :: Parser [Block]
xmlBlocks = do
  skipSpaces
  _ <- openTag "body"
  skipSpaces
  blocks <- many (skipSpaces *> xmlBlock <* skipSpaces)
  skipSpaces
  _ <- closeTag "body"
  pure blocks

xmlBlock :: Parser Block
xmlBlock =
      xmlSection
  <|> xmlCodeBlock
  <|> xmlBulletList
  <|> xmlImageBlock
  <|> xmlPara

-- Parser pour les images comme blocs
xmlImageBlock :: Parser Block
xmlImageBlock = do
  attrs <- openTag "image"
  let src = maybe "" id (lookup "src" attrs)
      alt = maybe [] strToInline (lookup "alt" attrs)
  _ <- closeTag "image"
  -- Encapsule l'image dans un Para pour la compatibilité avec l'AST
  pure $ Para [Image alt src]

xmlSection :: Parser Block
xmlSection = do
  attrs <- openTag "section"
  skipSpaces
  let level = maybe 1 read (lookup "level" attrs)
  title <- betweenTags "title" (many xmlInline)
  blocks <- many (skipSpaces *> xmlBlock <* skipSpaces)
  skipSpaces
  _ <- closeTag "section"
  pure $ Section level (Just title) blocks

xmlCodeBlock :: Parser Block
xmlCodeBlock = do
  attrs <- openTag "code"
  let language = maybe "" id (lookup "language" attrs)
  content <- takeTill (lookAhead (closeTag "code"))
  _ <- closeTag "code"
  pure $ CodeBlock content

-- Fonction auxiliaire pour parser le contenu d'une liste
parseListContents :: Parser [[Block]]
parseListContents = many (skipSpaces *> (xmlListItem
  <|> nestedListAsItem) <* skipSpaces)

xmlBulletList :: Parser Block
xmlBulletList = do
  skipSpaces
  attrs <- openTag "list"
  skipSpaces
  contents <- parseListContents
  skipSpaces
  _ <- closeTag "list"
  pure $ BulletList contents

-- Parser pour les listes imbriquées
xmlNestedList :: Parser Block
xmlNestedList = xmlBulletList

xmlListItem :: Parser [Block]
xmlListItem = do
  skipSpaces
  _ <- openTag "item"
  skipSpaces
  content <- many xmlInline  -- Parser le contenu de l'item
  skipSpaces
  _ <- closeTag "item"
  pure [Para content]

nestedListAsItem :: Parser [Block]
nestedListAsItem = do
  nested <- xmlNestedList
  pure [nested]  -- Transforme le Block en [Block] pour compatibilité avec xmlListItem

xmlPara :: Parser Block
xmlPara = do
  _ <- openTag "paragraph"
  content <- many xmlInline
  _ <- closeTag "paragraph"
  pure $ Para (cleanWhitespaceAroundQuotes content)

-- Fonction auxiliaire pour nettoyer les espaces autour des citations
cleanWhitespaceAroundQuotes :: [Inline] -> [Inline]
cleanWhitespaceAroundQuotes [] = []
cleanWhitespaceAroundQuotes [x] = [x]
cleanWhitespaceAroundQuotes (Str s1:Quote q:Str s2:rest)
  | all isWhitespace s1 && all isWhitespace s2 =
      Quote q : cleanWhitespaceAroundQuotes rest
cleanWhitespaceAroundQuotes (x:xs) = x : cleanWhitespaceAroundQuotes xs

-- Fonction auxiliaire pour vérifier si une chaîne est composée uniquement d'espaces
isWhitespace :: Char -> Bool
isWhitespace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

----------------------------------------------------------------
-- XML Inline Parsing
----------------------------------------------------------------

xmlInline :: Parser Inline
xmlInline =
      xmlBold
  <|> xmlItalic
  <|> xmlUnderline
  <|> xmlCodeInline
  <|> xmlLink
  <|> xmlImage
  <|> xmlBlockQuote
  <|> xmlStr

xmlBold :: Parser Inline
xmlBold = do
  _ <- openTag "bold"
  content <- many xmlInline
  _ <- closeTag "bold"
  pure $ Bold content

xmlItalic :: Parser Inline
xmlItalic = do
  _ <- openTag "italic"
  content <- many xmlInline
  _ <- closeTag "italic"
  pure $ Italic content

xmlUnderline :: Parser Inline
xmlUnderline = do
  _ <- openTag "underline"
  content <- many xmlInline
  _ <- closeTag "underline"
  pure $ Underline content

xmlCodeInline :: Parser Inline
xmlCodeInline = do
  _ <- openTag "code"
  content <- takeTill (lookAhead (closeTag "code"))
  _ <- closeTag "code"
  pure $ CodeInline content

xmlLink :: Parser Inline
xmlLink = do
  attrs <- openTag "link"
  let url = maybe "" id (lookup "href" attrs)
  text <- many xmlInline
  _ <- closeTag "link"
  pure $ Link text url

xmlImage :: Parser Inline
xmlImage = do
  attrs <- openTag "image"
  let src = maybe "" id (lookup "src" attrs)
      alt = maybe [] strToInline (lookup "alt" attrs)
  _ <- closeTag "image"
  pure $ Image alt src

xmlStr :: Parser Inline
xmlStr = Str <$> some (satisfy (\c -> c /= '<' && c /= '>'))

xmlBlockQuote :: Parser Inline
xmlBlockQuote = do
  _ <- openTag "blockquote"
  content <- takeTill (lookAhead (closeTag "blockquote"))
  _ <- closeTag "blockquote"
  pure $ Quote [Str content]