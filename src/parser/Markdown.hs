{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Markdown - Markdown specific parsing
-}


module Parser.Markdown 
  ( mdHeader
--   , mdBlock
--   , mdTitle
--   , mdAuthors
--   , mdDate
--   , mdCodeBlock
--   , mdPara
--   , mdSection
--   , mdBulletList
  ) where

import Core.Ast
import Core.Library

fence :: Parser ()
fence = stringP "---" *> newline

-- mdHeader :: Parser Header
-- mdHeader = traceP "mdHeader" $
--   between fence fence $
--     Header <$> mdTitle
--            <*> mdAuthors
--            <*> mdDate

-- mdTitle :: Parser [Inline]
-- mdTitle = traceP "mdTitle" $ do
--   raw <- takeTill fence
--   case extractMeta "title" raw of
--     Just t  -> pure (strToInline t)
--     Nothing -> pure []

-- mdAuthors :: Parser (Maybe [Inline])
-- mdAuthors = traceP "mdAuthors" $ do
--   raw <- takeTill fence
--   pure (fmap strToInline (extractMeta "author" raw))

-- mdDate :: Parser (Maybe String)
-- mdDate = traceP "mdDate" $ do
--   raw <- takeTill fence
--   pure (extractMeta "date" raw)


mdHeader :: Parser Header
mdHeader =  traceP "mdHeader" $
    between fence fence $ do
  raw <- takeTill fence               -- UN SEUL appel
  let t = maybe [] strToInline (extractMeta "title"  raw)
      a = fmap strToInline            -- Maybe String -> Maybe [Inline]
           (extractMeta "author" raw)
      d = extractMeta "date" raw      -- Maybe String
  pure Header
    { title   = t
    , authors = a
    , date    = d
    }