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
xmlDocument = traceP "xmlDocument" $ do
  skipSpaces
  _ <- openTag "document"
  skipSpaces
  header <- xmlHeader
  skipSpaces
  blocks <- xmlBlocks
  skipSpaces
  _ <- closeTag "document"
  pure $ Document header blocks

xmlHeader :: Parser Header
xmlHeader = traceP "xmlHeader" $ do
  skipSpaces
  attrs <- openTag "header"
  let title = maybe [] strToInline (lookup "title" attrs)
      authors = fmap strToInline (lookup "author" attrs)
      date = lookup "date" attrs
  skipSpaces
  _ <- closeTag "header"
  pure Header {
    title = title,
    authors = authors,
    date = date
  }

----------------------------------------------------------------
-- XML Block Parsing
----------------------------------------------------------------

xmlBlocks :: Parser [Block]
xmlBlocks = traceP "xmlBlocks" $ do
  skipSpaces
  _ <- openTag "body"
  skipSpaces
  blocks <- many (skipSpaces *> xmlBlock <* skipSpaces)
  skipSpaces
  _ <- closeTag "body"
  pure blocks

xmlBlock :: Parser Block
xmlBlock = traceP "xmlBlock" $
      xmlSection
  <|> xmlCodeBlock
  <|> xmlBulletList
  <|> xmlPara

xmlSection :: Parser Block
xmlSection = traceP "xmlSection" $ do
  attrs <- openTag "section"
  skipSpaces
  let level = maybe 1 read (lookup "level" attrs)
  title <- betweenTags "title" (many xmlInline)
  blocks <- many (skipSpaces *> xmlBlock <* skipSpaces)
  skipSpaces
  _ <- closeTag "section"
  pure $ Section level (Just title) blocks

xmlCodeBlock :: Parser Block
xmlCodeBlock = traceP "xmlCodeBlock" $ do
  attrs <- openTag "code"
  let language = maybe "" id (lookup "language" attrs)
  content <- takeTill (lookAhead (closeTag "code"))
  _ <- closeTag "code"
  pure $ CodeBlock content

xmlBulletList :: Parser Block
xmlBulletList = traceP "xmlBulletList" $ do
  skipSpaces
  attrs <- openTag "list"
  skipSpaces
  
  -- Parser les items (chaque item peut contenir des blocs imbriqués)
  items <- many (skipSpaces *> xmlListItem <* skipSpaces)
  
  skipSpaces
  _ <- closeTag "list"
  pure $ BulletList items

-- Nouveau parser pour les listes imbriquées
xmlNestedList :: Parser Block
xmlNestedList = xmlBulletList

xmlListItem :: Parser [Block]
xmlListItem = traceP "xmlListItem" $ do
  skipSpaces  -- Ajouté pour ignorer les espaces initiaux
  _ <- openTag "item"
  skipSpaces  -- Ajouté pour ignorer les espaces après la balise
  content <- many xmlInline  -- Parser le contenu de l'item
  skipSpaces  -- Ajouté pour ignorer les espaces avant la balise de fermeture
  _ <- closeTag "item"
  pure [Para content]

xmlPara :: Parser Block
xmlPara = traceP "xmlPara" $ do
  _ <- openTag "paragraph"
  content <- many xmlInline
  _ <- closeTag "paragraph"
  pure $ Para content

----------------------------------------------------------------
-- XML Inline Parsing
----------------------------------------------------------------

xmlInline :: Parser Inline
xmlInline = traceP "xmlInline" $
      xmlBold
  <|> xmlItalic
  <|> xmlUnderline
  <|> xmlCodeInline
  <|> xmlLink
  <|> xmlImage
  <|> xmlBlockQuote
  <|> xmlStr

xmlBold :: Parser Inline
xmlBold = traceP "xmlBold" $ do
  _ <- openTag "bold"
  content <- many xmlInline
  _ <- closeTag "bold"
  pure $ Bold content

xmlItalic :: Parser Inline
xmlItalic = traceP "xmlItalic" $ do
  _ <- openTag "italic"
  content <- many xmlInline
  _ <- closeTag "italic"
  pure $ Italic content

xmlUnderline :: Parser Inline
xmlUnderline = traceP "xmlUnderline" $ do
  _ <- openTag "underline"
  content <- many xmlInline
  _ <- closeTag "underline"
  pure $ Underline content

xmlCodeInline :: Parser Inline
xmlCodeInline = traceP "xmlCodeInline" $ do
  _ <- openTag "code"
  content <- takeTill (lookAhead (closeTag "code"))
  _ <- closeTag "code"
  pure $ CodeInline content

xmlLink :: Parser Inline
xmlLink = traceP "xmlLink" $ do
  attrs <- openTag "link"
  let url = maybe "" id (lookup "href" attrs)
  text <- many xmlInline
  _ <- closeTag "link"
  pure $ Link text url

xmlImage :: Parser Inline
xmlImage = traceP "xmlImage" $ do
  attrs <- openTag "image"
  let src = maybe "" id (lookup "src" attrs)
      alt = maybe [] strToInline (lookup "alt" attrs)
  _ <- closeTag "image"
  pure $ Image alt src

xmlStr :: Parser Inline
xmlStr = traceP "xmlStr" $ Str <$> some (satisfy (\c -> c /= '<' && c /= '>'))

xmlBlockQuote :: Parser Inline
xmlBlockQuote = traceP "xmlBlockQuote" $ do
  _ <- openTag "blockquote"
  content <- takeTill (lookAhead (closeTag "blockquote"))
  _ <- closeTag "blockquote"
  pure $ Quote [Str content]