{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Parser
-}

module Parser.Parseur
    ( FileType(..)  -- Removed the extra comma here
    , parseTitleOnly
    ) where

import Data.Char (isSpace, isAlpha)
import Core.Ast 
import Core.Core (Parser(..), runParser, charP, stringP, anyChar, satisfy,
                between, manyTill, takeTill, sepBy, skipSpaces,
                openTag, closeTag, quotedString, jsonKey, newline)
import Control.Applicative (Alternative(..), many, some, (<|>))

import Data.List (isPrefixOf)
import Data.Char (toLower)
import Debug.Trace (trace)

dbg :: String -> Parser a -> Parser a
dbg label (Parser p) = Parser $ \s ->
  trace ("↪ try " ++ label ++ " on: " ++ take 40 s) $
    case p s of
      Nothing        -> trace ("✗ fail " ++ label) Nothing
      ok@(Just _)    -> trace ("✓ ok   " ++ label) ok


data FileType = Markdown | XML | JSON
  deriving (Show, Eq)



mdTitle :: Parser String
mdTitle = dbg "mdTitle" $ do
      _   <- stringP "---" *> newline
      raw <- manyTill anyChar (newline *> stringP "---")
      pure (extractTitle raw)
  where
    extractTitle txt =
      let firstLine = case lines txt of
                        []    -> ""
                        (l:_) -> l
          stripLabel l =
            let l' = dropWhile isSpace l
            in if "title:" `isPrefixOf` map toLower l'
                 then trim (drop 1 (dropWhile (/= ':') l'))
                 else trim l'
      in stripLabel firstLine

    trim = f . f  where f = reverse . dropWhile isSpace




xmlTitle :: Parser String
xmlTitle = ( do
  attrs <- openTag "header"
  let ttl = maybe "" id (lookup "title" attrs)
  closeTag "header"
  pure ttl
  )


jsonTitle :: Parser String
jsonTitle =
  jsonKey "title" *> quotedString
  

------------------------------------------------------------
-- 2 · top dispatch
------------------------------------------------------------

titleParserFor :: FileType -> Parser String
titleParserFor = \s -> case s of
  Markdown -> mdTitle
  XML      -> xmlTitle
  JSON     -> jsonTitle

------------------------------------------------------------
-- 3 · public function
------------------------------------------------------------

-- | Parse only the title and build a Document with empty body.
--   Returns Left msg on failure.
parseTitleOnly :: FileType -> String -> Either String Document
parseTitleOnly ft input =
  case runParser (titleParserFor ft <* skipGarbage) input of
    Just (t, _rest) ->
         Right $ Document (Header { title   = [Str t]   -- simple inline
                                  , authors = Nothing
                                  , date    = Nothing }) []
    Nothing -> Left "title not found / wrong syntax"
  where
    skipGarbage = pure ()   -- replace by eof if you want no trailing chars