{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Markdown - Markdown specific parsing
-}


module Parser.Markdown
  ( mdHeader
  , mdBlocks
  ) where

import Core.Ast
import Core.Library

import Control.Applicative    ((<|>), many, some)



----------------------------------------------------------------
-- Local Helpers
----------------------------------------------------------------

fence :: Parser ()
fence = () <$ stringP "---" <* newline

space1 :: Parser ()
space1 = () <$ some (satisfy (\c -> c == ' ' || c == '\t'))

skipSpaces1 :: Parser ()
skipSpaces1 = () <$ many (satisfy (\c -> c == ' ' || c == '\t'))


skipEmptyLines :: Parser ()
skipEmptyLines = () <$ many (skipSpaces1 *> newline)

plainText :: Parser Inline
plainText = Str <$> some (satisfy (\c -> c /= '*'
  && c /= '_' && c /= '`' && c /= '[' && c /= '!' && c /= '\n'))

plainTextNoDelims :: String -> Parser Inline
plainTextNoDelims delims = Str
  <$> some (satisfy (\c -> not (c `elem` (delims ++ "\n[]()!`"))))

----------------------------------------------------------------
-- Principal Parser
----------------------------------------------------------------

mdHeader :: Parser Header
mdHeader = between fence fence $ do
  raw <- takeTill fence
  let t = maybe [] strToInline (extractMeta "title" raw)
      a = fmap strToInline (extractMeta "author" raw)
      d = extractMeta "date" raw
  pure Header { title = t, authors = a, date = d }

mdBlocks :: Parser [Block]
mdBlocks = skipEmptyLines *> many (mdBlock <* skipEmptyLines)

mdBlock :: Parser Block
mdBlock = -- traceP "mdBlock" $
      mdSection
    <|> mdCodeBlock
    <|> mdBulletList
    <|> mdPara

-------------------------------------------------------------------
-- block parsers

mdSection :: Parser Block
mdSection = do
  hashes <- some (charP '#')
  let level = length hashes
  skipSpaces1
  headerTitle <- manyTill plainText newline
  blocks <- many mdBlock
  pure $ Section level (Just headerTitle) blocks

mdCodeBlock :: Parser Block
mdCodeBlock = do
  lang <- openFence
  content <- takeTill closeFence
  _ <- closeFence
  pure $ CodeBlock lang content
  where
    openFence = stringP "```" *> takeTill newline <* newline
    closeFence = stringP "```" <* (newline <|> lookAhead eof)

mdBulletList :: Parser Block
mdBulletList = BulletList <$> some listItem
  where
    listItem = do
      _ <- satisfy (\c -> c == '-' || c == '*' || c == '+') <* space1
      content <- manyTill mdInline newline
      skipEmptyLines
      pure [Para content]


mdPara :: Parser Block
mdPara = Para <$> someTill mdInline (newline <|> lookAhead eof)


------------------------------------------------------------------------
-- Inline parsers

mdInline :: Parser Inline
mdInline = -- traceP "mdInline" $
    mdBold
    <|> mdItalic
    <|> mdUnderline
    <|> mdCodeInline
    <|> mdLink
    <|> mdImage
    <|> mdQuote
    <|> plainText


mdBold :: Parser Inline
mdBold = -- traceP "mdBold" $
  Bold <$> betweenConsume
    (stringP "**")
    (stringP "**")
    (many mdInline)

mdItalic :: Parser Inline
mdItalic = Italic <$> do
  _ <- lookAhead (charP '*' *> notFollowedBy (charP '*'))
  _ <- charP '*'
  content <- manyTill mdInline (lookAhead (charP '*'))
  _ <- charP '*'
  pure content

mdUnderline :: Parser Inline
mdUnderline = Underline <$> between
    (stringP "__")
    (stringP "__")
    -- (many (mdItalic <|> mdCodeInline <|> mdLink <|> mdImage <|> plainTextNoDelims "__"))
    (many mdInline)


mdCodeInline :: Parser Inline
mdCodeInline = CodeInline <$> between
    (charP '`')
    (charP '`')
    (many (satisfy (/= '`')))

mdLink :: Parser Inline
mdLink = Link
    <$> between (charP '[') (charP ']') (many (plainTextNoDelims "[]"))
    <*> between (charP '(') (charP ')') (takeTill (charP ')'))

mdImage :: Parser Inline
mdImage = Image
    <$> between (stringP "![") (charP ']') (many (plainTextNoDelims "[]"))
    <*> between (charP '(') (charP ')') (takeTill (charP ')'))

mdQuote :: Parser Inline
mdQuote = do
  _ <- charP '>' <* optional space1
  content <- manyTill anyChar (newline <|> lookAhead eof)
  pure $ Quote [Str content]
