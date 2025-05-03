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
import Data.Char (isSpace)

import Control.Applicative ((<|>), many, some)

----------------------------------------------------------------
-- XML Header Parsing
----------------------------------------------------------------

-- Adjust the section levels based on the parent level
adjustSectionLevels :: [Block] -> [Block]
adjustSectionLevels = go 0
  where
    go _ [] = []
    go parentLevel (Section explicitLevel title blocks : rest) =
      let newLevel = if explicitLevel == 0
                    then parentLevel + 1
                    else explicitLevel
          adjustedBlocks = go newLevel blocks
      in Section newLevel title adjustedBlocks : go parentLevel rest
    go parentLevel (other : rest) = other : go parentLevel rest

-- Parse the content of the document
parseDocumentContent :: Parser (Header, [Block])
parseDocumentContent = do
  skipSpaces
  header <- xmlHeader
  skipSpaces
  blocks <- xmlBlocks
  skipSpaces
  pure (header, blocks)

-- Parse the XML document
xmlDocument :: Parser Document
xmlDocument = do
  _ <- openTag "document" <* skipSpaces
  (header, rawBlocks) <- parseDocumentContent
  _ <- closeTag "document"
  let adjustedBlocks = adjustSectionLevels rawBlocks
  pure $ Document header adjustedBlocks

-- Create a header from attributes
mkHeader :: [(String, String)] -> Header
mkHeader attrs = Header {
  title = maybe [] strToInline (lookup "title" attrs),
  authors = fmap strToInline (lookup "author" attrs),
  date = lookup "date" attrs
}

-- Extract attributes from header tag
extractHeaderAttributes :: [(String, String)] -> (([Inline]), Maybe String, Maybe String)
extractHeaderAttributes attrs =
  ( maybe [] strToInline (lookup "title" attrs)
  , lookup "author" attrs
  , lookup "date" attrs
  )

-- Parse internal author and date tags
parseHeaderInternalTags :: Parser (Maybe [Inline], Maybe String)
parseHeaderInternalTags = do
  skipSpaces
  authorTag <- optional (betweenTags "author" (many xmlInline))
  skipSpaces
  dateTag <- optional (betweenTags "date"
    (takeTill (lookAhead (closeTag "date"))))
  skipSpaces
  pure (authorTag, dateTag)

-- Combine attribute and tag information
combineHeaderInfo :: ([Inline], Maybe String, Maybe String) -> (Maybe [Inline], Maybe String) -> Header
combineHeaderInfo (title, authorAttr, dateAttr) (authorTag, dateTag) =
  let authors = case authorTag of
                 Just authorContent -> Just authorContent
                 Nothing -> fmap strToInline authorAttr
      date = case dateTag of
              Just dateContent -> Just dateContent
              Nothing -> dateAttr
  in Header { title = title, authors = authors, date = date }

-- Main header parsing function (significantly shortened)
xmlHeader :: Parser Header
xmlHeader = do
  skipSpaces
  attrs <- openTag "header"
  let attrInfo = extractHeaderAttributes attrs
  tagInfo <- parseHeaderInternalTags
  _ <- closeTag "header"
  pure $ combineHeaderInfo attrInfo tagInfo

----------------------------------------------------------------
-- XML Block Parsing
----------------------------------------------------------------

-- Parse the content of the body
xmlBlocks :: Parser [Block]
xmlBlocks = do
  skipSpaces
  _ <- openTag "body"
  skipSpaces
  blocks <- many (skipSpaces *> xmlBlock <* skipSpaces)
  skipSpaces
  _ <- closeTag "body"
  pure blocks

-- Parse the content of a block
xmlBlock :: Parser Block
xmlBlock =
      xmlSection
  <|> xmlCodeBlock
  <|> xmlCodeBlockTag
  <|> xmlBulletList
  <|> xmlImageBlock
  <|> xmlPara

-- Parse the content of a code block
xmlCodeBlock :: Parser Block
xmlCodeBlock = do
  attrs <- openTag "code"
  let language = maybe "" id (lookup "language" attrs)
  content <- takeTill (lookAhead (closeTag "code"))
  _ <- closeTag "code"
  pure $ CodeBlock language content

-- Parse the content of a code block with language attribute
parseCodeblockLanguage :: Parser String
parseCodeblockLanguage = do
  attrs <- openTag "codeblock"
  pure $ maybe "" id (lookup "language" attrs)

-- Parse the content of a code block with paragraphs
parseCodeblockParagraphs :: Parser [String]
parseCodeblockParagraphs = do
  skipSpaces
  paragraphs <- many (betweenTags "paragraph"
    (takeTill (lookAhead (closeTag "paragraph"))))
  skipSpaces
  pure paragraphs

-- Parse the content of a code block with raw content
parseRawCodeblockContent :: Parser String
parseRawCodeblockContent = takeTill (lookAhead (closeTag "codeblock"))

-- Extract the content of a code block
extractCodeblockContent :: [String] -> Parser String
extractCodeblockContent paragraphs
  | null paragraphs = parseRawCodeblockContent
  | otherwise = pure (unlines paragraphs)

-- Parse the content of a code block with language and paragraphs
xmlCodeBlockTag :: Parser Block
xmlCodeBlockTag = do
  language <- parseCodeblockLanguage
  paragraphs <- parseCodeblockParagraphs
  content <- extractCodeblockContent paragraphs
  _ <- closeTag "codeblock"
  pure $ CodeBlock language content

-- Extract the image URL from attributes
extractImageUrl :: [(String, String)] -> String
extractImageUrl attrs = maybe (maybe "" id (lookup "url" attrs))
  id (lookup "src" attrs)

-- Determine the alt text for the image
determineAltText :: Maybe String -> [(String, String)] -> [Inline]
determineAltText altContent attrs =
  case (altContent, lookup "alt" attrs) of
    (Just content, _) | not (all isSpace content) -> strToInline content
    (_, Just altText) -> strToInline altText
    _ -> []

-- Parse the content of an image block
xmlImageBlock :: Parser Block
xmlImageBlock = do
  attrs <- openTag "image"
  let src = extractImageUrl attrs
  altContent <- optional (takeTill (lookAhead (closeTag "image")))
  let alt = determineAltText altContent attrs
  _ <- closeTag "image"
  pure $ Para [Image alt src]

-- Extract section attributes (level and title)
extractSectionAttributes :: [(String, String)] -> (Int, Maybe String)
extractSectionAttributes attrs =
  ( maybe 0 read (lookup "level" attrs)
  , lookup "title" attrs
  )

-- Determine the section title based on attributes or tags
determineSectionTitle :: Maybe [Inline] -> Maybe String -> Maybe [Inline]
determineSectionTitle titleTag titleAttr =
  case titleTag of
    Just titleContent -> Just titleContent
    Nothing -> fmap strToInline titleAttr

-- Parse the content of a section
parseSectionContent :: Parser [Block]
parseSectionContent = many (skipSpaces *> xmlBlock <* skipSpaces)

-- Parse the content of a section with attributes
xmlSection :: Parser Block
xmlSection = do
  attrs <- openTag "section"
  skipSpaces
  let (explicitLevel, titleAttr) = extractSectionAttributes attrs
  titleTag <- optional (betweenTags "title" (many xmlInline))
  let sectionTitle = determineSectionTitle titleTag titleAttr
  blocks <- parseSectionContent
  skipSpaces
  _ <- closeTag "section"
  pure $ Section explicitLevel sectionTitle blocks

-- Parse the content of a list item
parseListContents :: Parser [[Block]]
parseListContents = many (skipSpaces *> (xmlListItem
  <|> xmlParaAsListItem <|> nestedListAsItem) <* skipSpaces)

-- Parse the content of a list item
xmlParaAsListItem :: Parser [Block]
xmlParaAsListItem = do
  content <- betweenTags "paragraph" (many xmlInline)
  pure [Para content]

-- Parse the content of an ordered list
parseOrderedList :: Parser Block
parseOrderedList = do
  contents <- parseListContents
  pure $ orderedListToParagraphs contents

-- Parse the content of an unordered list
parseUnorderedList :: Parser Block
parseUnorderedList = do
  contents <- parseListContents
  pure $ BulletList 0 contents

-- Parse the content of a bullet list
xmlBulletList :: Parser Block
xmlBulletList = do
  skipSpaces
  attrs <- openTag "list"
  let isOrdered = maybe False (== "ordered") (lookup "type" attrs)
  skipSpaces
  result <- if isOrdered then parseOrderedList else parseUnorderedList
  skipSpaces
  _ <- closeTag "list"
  pure result

-- Extract the content of a list item
extractContent :: [Block] -> [Inline]
extractContent [Para inlines] = inlines
extractContent _ = [Str "?"]

-- Create a numbered item for ordered lists
numberItem :: Int -> [Inline] -> Block
numberItem n inlines = Para [Str ((show n ++ ". ")
  ++ concatMap inlineToString inlines)]

-- Convert inline elements to a string
inlineToString :: Inline -> String
inlineToString (Str s) = s
inlineToString (Bold inlines) = concatMap inlineToString inlines
inlineToString (Italic inlines) = concatMap inlineToString inlines
inlineToString (Underline inlines) = concatMap inlineToString inlines
inlineToString (CodeInline s) = s
inlineToString (Link inlines _) = concatMap inlineToString inlines
inlineToString (Image inlines _) = concatMap inlineToString inlines
inlineToString (Quote inlines) = concatMap inlineToString inlines

-- Convert an ordered list to paragraphs
orderedListToParagraphs :: [[Block]] -> Block
orderedListToParagraphs items =
  let numberedParas = zipWith numberItem [1..] (map extractContent items)
  in Section 0 Nothing numberedParas

-- Convert an unordered list to paragraphs
xmlNestedList :: Parser Block
xmlNestedList = xmlBulletList

-- Parse the content of a list item
xmlListItem :: Parser [Block]
xmlListItem = do
  skipSpaces
  _ <- openTag "item"
  skipSpaces
  content <- many xmlInline  -- Parser le contenu de l'item
  skipSpaces
  _ <- closeTag "item"
  pure [Para content]

-- Parse the content of a nested list item
nestedListAsItem :: Parser [Block]
nestedListAsItem = do
  nested <- xmlNestedList
  pure [nested]

-- Parse the content of a paragraph
xmlPara :: Parser Block
xmlPara = do
  _ <- openTag "paragraph"
  content <- many xmlInline
  _ <- closeTag "paragraph"
  pure $ Para (cleanWhitespaceAroundQuotes content)

-- Remove whitespace around quotes
cleanWhitespaceAroundQuotes :: [Inline] -> [Inline]
cleanWhitespaceAroundQuotes [] = []
cleanWhitespaceAroundQuotes [x] = [x]
cleanWhitespaceAroundQuotes (Str s1:Quote q:Str s2:rest)
  | all isWhitespace s1 && all isWhitespace s2 =
      Quote q : cleanWhitespaceAroundQuotes rest
cleanWhitespaceAroundQuotes (x:xs) = x : cleanWhitespaceAroundQuotes xs

-- Parse the content of a blockquote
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
  let url = maybe "" id (lookup "url" attrs)
  text <- many xmlInline
  _ <- closeTag "link"
  pure $ Link text url

-- Parse the content of an image
xmlImage :: Parser Inline
xmlImage = do
  attrs <- openTag "image"
  let src = extractImageUrl attrs
  altContent <- optional (takeTill (lookAhead (closeTag "image")))
  let alt = determineAltText altContent attrs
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