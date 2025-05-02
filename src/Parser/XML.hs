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

-- Ajout de cette fonction au module
adjustSectionLevels :: [Block] -> [Block]
adjustSectionLevels = go 0
  where
    go _ [] = []
    go parentLevel (Section explicitLevel title blocks : rest) =
      let newLevel = if explicitLevel == 0 
                    then parentLevel + 1  -- Niveau automatique basé sur l'imbrication
                    else explicitLevel    -- Niveau explicite fourni par l'attribut
          adjustedBlocks = go newLevel blocks  -- Ajuste récursivement les enfants
      in Section newLevel title adjustedBlocks : go parentLevel rest
    go parentLevel (other : rest) = other : go parentLevel rest

-- Modification de la fonction xmlDocument pour utiliser l'ajustement
xmlDocument :: Parser Document
xmlDocument = do
  skipSpaces
  _ <- openTag "document"
  skipSpaces
  header <- xmlHeader
  skipSpaces
  rawBlocks <- xmlBlocks
  skipSpaces
  _ <- closeTag "document"
  -- Ajuste les niveaux des sections basés sur l'imbrication
  let adjustedBlocks = adjustSectionLevels(rawBlocks)
  pure $ Document header adjustedBlocks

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
  let title = maybe [] strToInline (lookup "title" attrs)
      authorAttr = lookup "author" attrs
      dateAttr = lookup "date" attrs

  -- Tente de parser les tags <author> et <date> internes
  skipSpaces
  authorTag <- optional (betweenTags "author" (many xmlInline))
  skipSpaces
  dateTag <- optional (betweenTags "date" (takeTill (lookAhead (closeTag "date"))))
  skipSpaces

  -- Ferme le tag header
  _ <- closeTag "header"

  -- Priorise les tags internes s'ils existent, sinon utilise les attributs
  let authors = case authorTag of
                 Just authorContent -> Just authorContent
                 Nothing -> fmap strToInline authorAttr
      date = case dateTag of
              Just dateContent -> Just dateContent
              Nothing -> dateAttr
  pure $ Header { title = title, authors = authors, date = date }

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
  <|> xmlCodeBlock      -- Gérer <code> comme bloc
  <|> xmlCodeBlockTag   -- Nouveau parser pour <codeblock>
  <|> xmlBulletList
  <|> xmlImageBlock
  <|> xmlPara

-- Le parser existant pour <code> comme bloc
xmlCodeBlock :: Parser Block
xmlCodeBlock = do
  attrs <- openTag "code"
  let language = maybe "" id (lookup "language" attrs)
  content <- takeTill (lookAhead (closeTag "code"))
  _ <- closeTag "code"
  -- Si CodeBlock prend maintenant deux paramètres (langage et contenu)
  pure $ CodeBlock language content

-- Nouveau parser pour le tag <codeblock> avec support du langage
xmlCodeBlockTag :: Parser Block
xmlCodeBlockTag = do
  attrs <- openTag "codeblock"
  let language = maybe "" id (lookup "language" attrs)
  
  -- D'abord essayer de chercher des paragraphes
  skipSpaces
  -- Essayez de parser des paragraphes
  paragraphs <- many (betweenTags "paragraph" (takeTill (lookAhead (closeTag "paragraph"))))
  skipSpaces
  
  -- Choisir entre contenu de paragraphe ou texte brut
  let content = if null paragraphs
                then do  -- Si pas de paragraphes, prendre le texte brut
                  rawText <- takeTill (lookAhead (closeTag "codeblock"))
                  pure rawText
                else pure (unlines paragraphs)  -- Sinon utiliser les paragraphes
  
  contentResult <- content
  _ <- closeTag "codeblock"
  pure $ CodeBlock language contentResult

-- Parser pour les images comme blocs
xmlImageBlock :: Parser Block
xmlImageBlock = do
  attrs <- openTag "image"
  
  -- Récupère l'URL soit de src, soit de url
  let src = maybe (maybe "" id (lookup "url" attrs)) id (lookup "src" attrs)
  
  -- Soit prendre l'attribut alt, soit parser le contenu entre balises
  altContent <- optional (takeTill (lookAhead (closeTag "image")))
  let alt = case (altContent, lookup "alt" attrs) of
             (Just content, _) | not (all isSpace content) -> strToInline content
             (_, Just altText) -> strToInline altText
             _ -> []
  
  _ <- closeTag "image"
  pure $ Para [Image alt src]

xmlSection :: Parser Block
xmlSection = do
  attrs <- openTag "section"
  skipSpaces
  
  -- Extrait le niveau explicite s'il existe, sinon utilise 0 (valeur spéciale indiquant "niveau automatique")
  let explicitLevel = maybe 0 read (lookup "level" attrs)
      titleAttr = lookup "title" attrs
  
  -- Parse le titre (soit comme attribut, soit comme tag)
  titleTag <- optional (betweenTags "title" (many xmlInline))
  let sectionTitle = case titleTag of
                      Just titleContent -> Just titleContent
                      Nothing -> fmap strToInline titleAttr
  
  -- Parse le contenu de la section
  blocks <- many (skipSpaces *> xmlBlock <* skipSpaces)
  
  skipSpaces
  _ <- closeTag "section"
  
  pure $ Section explicitLevel sectionTitle blocks

-- Fonction auxiliaire pour parser le contenu d'une liste
parseListContents :: Parser [[Block]]
parseListContents = many (skipSpaces *> (xmlListItem <|> xmlParaAsListItem <|> nestedListAsItem) <* skipSpaces)

-- Nouvelle fonction pour traiter les paragraphes comme des éléments de liste
xmlParaAsListItem :: Parser [Block]
xmlParaAsListItem = do
  content <- betweenTags "paragraph" (many xmlInline)
  pure [Para content]

parseOrderedList :: Parser Block
parseOrderedList = do
  contents <- parseListContents
  pure $ orderedListToParagraphs contents

parseUnorderedList :: Parser Block
parseUnorderedList = do
  contents <- parseListContents
  pure $ BulletList contents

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

-- Fonctions extraites à placer au niveau principal du module
extractContent :: [Block] -> [Inline]
extractContent [Para inlines] = inlines
extractContent _ = [Str "?"]

numberItem :: Int -> [Inline] -> Block
numberItem n inlines = Para [Str ((show n ++ ". ")
  ++ concatMap inlineToString inlines)]

inlineToString :: Inline -> String
inlineToString (Str s) = s
inlineToString (Bold inlines) = concatMap inlineToString inlines
inlineToString (Italic inlines) = concatMap inlineToString inlines
inlineToString (Underline inlines) = concatMap inlineToString inlines
inlineToString (CodeInline s) = s
inlineToString (Link inlines _) = concatMap inlineToString inlines
inlineToString (Image inlines _) = concatMap inlineToString inlines
inlineToString (Quote inlines) = concatMap inlineToString inlines

-- La fonction principale simplifiée
orderedListToParagraphs :: [[Block]] -> Block
orderedListToParagraphs items =
  let numberedParas = zipWith numberItem [1..] (map extractContent items)
  in Section 0 Nothing numberedParas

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
  let url = maybe "" id (lookup "url" attrs)
  text <- many xmlInline
  _ <- closeTag "link"
  pure $ Link text url

-- Pour les images en ligne
xmlImage :: Parser Inline
xmlImage = do
  attrs <- openTag "image"
  
  -- Récupère l'URL soit de src, soit de url
  let src = maybe (maybe "" id (lookup "url" attrs)) id (lookup "src" attrs)
  
  -- Soit prendre l'attribut alt, soit parser le contenu entre balises
  altContent <- optional (takeTill (lookAhead (closeTag "image")))
  let alt = case (altContent, lookup "alt" attrs) of
             (Just content, _) | not (all isSpace content) -> strToInline content
             (_, Just altText) -> strToInline altText
             _ -> []
  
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