{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Markdown - Markdown specific parsing
-}


module Parser.Markdown
  ( mdDocument
  ) where

import Core.Ast
import Core.Library

import Control.Applicative    ((<|>), many, some)
import Control.Monad (guard, void, replicateM)

----------------------------------------------------------------
-- Local Helpers
----------------------------------------------------------------

tryP :: Parser a -> Parser a
tryP p = Parser $ \input ->
  case runParser p input of
    Nothing          -> Nothing
    success@(Just _) -> success

fence :: Parser ()
fence = () <$ stringP "---" <* (newline <|> lookAhead eof)

space1 :: Parser ()
space1 = () <$ some (satisfy (\c -> c == ' ' || c == '\t'))

skipEmptyLines :: Parser ()
skipEmptyLines =
  () <$ many
        ( optional (many (satisfy (\c -> c == ' ' || c == '\t')))  -- blancs horizontaux
       *> (   void (charP '\n')                                    -- LF
          <|> void (charP '\r' *> optional (charP '\n'))           -- CR ou CRLF
          )
        )

plainText :: Parser Inline
plainText = Str <$> some (satisfy (\c -> c /= '*'
  && c /= '_' && c /= '`' && c /= '[' && c /= '!' && c /= '\n'))

plainTextNoDelims :: String -> Parser Inline
plainTextNoDelims delims = Str
  <$> some (satisfy (\c -> not (c `elem` (delims ++ "\n[]()!`"))))

spaceOrTab :: Parser Char
spaceOrTab = satisfy (\c -> c == ' ' || c == '\t')


width :: String -> Int
width = sum . map (\c -> if c == '\t' then 4 else 1)

-- look indent without consuming
indentWidth :: Parser Int
indentWidth = fmap width . lookAhead $ many spaceOrTab

bulletMark :: Parser Char
bulletMark = satisfy (\c -> c == '-' || c == '*' || c == '+')

----------------------------------------------------------------
-- Principal Parser
----------------------------------------------------------------

mdDocument :: Parser Document
mdDocument = Document <$> mdHeader <*> ( mdBlocks <|> pure [] )

mdHeader :: Parser Header
mdHeader = between fence fence $ do
  raw <- takeTill fence
  let t = maybe [] strToInline (extractMeta "title" raw)
      a = fmap strToInline (extractMeta "author" raw)
      d = extractMeta "date" raw
  if null t
    then Parser $ const Nothing
    else pure Header { title = t, authors = a, date = d }

mdBlocks :: Parser [Block]
mdBlocks = skipEmptyLines *>
  (adjustSectionHierarchy 0 <$> many (mdBlock <* skipEmptyLines))

mdBlock :: Parser Block
mdBlock =
      tryP mdSection
  <|> tryP mdCodeBlock
  <|> tryP mdBulletList
  <|> mdPara

-------------------------------------------------------------------
-- block parsers

mdSection :: Parser Block
mdSection = do
  level  <- length <$> some (charP '#')
  _      <- space1
  parsedTitle <- optional (manyTill mdInline (lookAhead newline))
  _      <- newline
  skipEmptyLines
  blocks <- manyMaybe (mdBlockInSection level)
  let adjustedBlocks = adjustSectionHierarchy level blocks -- Adjust hierarchy here
  pure $ Section level parsedTitle adjustedBlocks

-- helper for parser section
-----------------------------------------------------------------

-- Helper to repeatedly apply a parser that might return Nothing
manyMaybe :: Parser (Maybe a) -> Parser [a]
manyMaybe p = do
  mx <- p
  case mx of
    Nothing -> pure []
    Just x -> (x:) <$> manyMaybe p

-- 2.  Détection de fin de section
checkIfSectionEnd :: Int -> Parser Bool
checkIfSectionEnd level =
      (eof *> pure True)
  <|> (lookAhead $ do
          lvl <- peekSectionHeader
          pure (lvl <= level))
  <|> pure False

peekSectionHeader :: Parser Int
peekSectionHeader = do
  hashes <- some (charP '#')
  _      <- space1
  pure (length hashes)

-- Helper function to create intermediate empty sections if level jumps occur
createIntermediateSections :: Int -> Int -> Block -> Block
createIntermediateSections currentTargetLevel finalLevel targetBlock =
  if currentTargetLevel == finalLevel then
    targetBlock
  else
    Section currentTargetLevel Nothing
      [createIntermediateSections (currentTargetLevel + 1)
      finalLevel targetBlock]

-- Helper function to adjust a single block's hierarchy
adjustBlock :: Int -> Block -> Block
adjustBlock parentLevel block = case block of
  Section subLevel mTitle subBlocks ->
    let adjustedSubBlocks = adjustSectionHierarchy subLevel subBlocks
    in if subLevel > parentLevel + 1 then
         createIntermediateSections (parentLevel + 1) subLevel
           (Section subLevel mTitle adjustedSubBlocks)
       else
         Section subLevel mTitle adjustedSubBlocks
  _ -> block

-- Helper function to recursively adjust section hierarchies
adjustSectionHierarchy :: Int -> [Block] -> [Block]
adjustSectionHierarchy _ [] = []
adjustSectionHierarchy parentLevel (b:bs) =
  adjustBlock parentLevel b : adjustSectionHierarchy parentLevel bs

mdBlockInSection :: Int -> Parser (Maybe Block)
mdBlockInSection level = do
  skipEmptyLines
  stop <- lookAhead (checkIfSectionEnd level)
  if stop
    then pure Nothing
    else Just <$> mdBlock

-- Continue parsing the block
-------------------------------------------------------------------

-- Helper to parse the opening fence of a code block
parseOpenFence :: Parser String
parseOpenFence = do
  _ <- stringP "```"
  langId <- takeTill newline
  _ <- newline
  pure $ trim langId

-- Helper to parse the closing fence of a code block
parseCloseFence :: Parser ()
parseCloseFence = void $ stringP "```" <* (newline <|> lookAhead eof)

mdCodeBlock :: Parser Block
mdCodeBlock = do
  lang <- parseOpenFence
  content <- takeTill parseCloseFence
  _ <- parseCloseFence
  pure $ CodeBlock lang content

mdPara :: Parser Block
mdPara = Para <$> someTill mdInline (newline <|> lookAhead eof)


mdBulletList :: Parser Block
mdBulletList = do
  skipEmptyLines
  baseIndent <- indentWidth
  mbBulletList baseIndent

-- | Parser for bullet lists. It takes the base indentation level and make it recursif
-----------------------------------------------------------------
parseInlinesTillNewline :: Parser [Inline]
parseInlinesTillNewline = manyTill mdInline (lookAhead (newline <|> eof))


mbBulletList :: Int -> Parser Block
mbBulletList base = BulletList base <$> some (listItem base)

consumeBulletPrefix :: Int -> Parser ()
consumeBulletPrefix base = do
  skipEmptyLines
  cur <- indentWidth
  guard (cur == base)
  _ <- replicateM base spaceOrTab
  _ <- bulletMark <* space1
  pure ()

-- Parse the content of a list item
parseListItemContent :: Parser [Inline]
parseListItemContent = do
  inline <- parseInlinesTillNewline
  _ <- optional newline
  skipEmptyLines
  pure inline


findSubList :: Int -> Parser (Maybe Block)
findSubList base = optional $ do
  nxt <- indentWidth
  guard (nxt > base)
  mbBulletList nxt


-- Parses the content (inline + optional sublist) after the bullet prefix
parseItemContentAndSublist :: Int -> Parser [Block]
parseItemContentAndSublist base = do
  inline <- parseListItemContent
  sub <- findSubList base
  skipEmptyLines
  pure $ case sub of
    Nothing -> [Para inline]
    Just bl -> [Para inline, bl]

listItem :: Int -> Parser [Block]
listItem base = consumeBulletPrefix base >> parseItemContentAndSublist base

------------------------------------------------------------------------
-- Inline parsers

mdInline :: Parser Inline
mdInline = -- traceP "mdInline" $
    mdBoldItalic
    <|> mdBold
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

mdBoldItalic :: Parser Inline
mdBoldItalic = Bold . (:[]) . Italic <$> betweenConsume
    (stringP "***")
    (stringP "***")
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
