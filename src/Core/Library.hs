{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Library  –  parsing mini-framework of the lib
-}

module Core.Library
  ( traceP                    -- debuger
   ---------------------------  type & runner
  , Parser(..)                -- 1. type parser and constructor 
    ---------------------------  2. based atoms
  , charP, stringP, anyChar, satisfy, digit, hexDigit
  , entity, lookAhead, eof
    ---------------------------  3. combinators
  , between, betweenConsume, manyTill, takeTill, someTill ,sepBy, optional, notFollowedBy
    ---------------------------  4. helpers 
  , trim, extractMeta, strToInline
    ---------------------------  5. specific atoms XML / JSON / Markdown
  , openTag, closeTag
  , quotedString, jsonKey, newline, skipSpaces, betweenTags
  ) where

import Control.Applicative (Alternative(..), (<|>))
import Data.Char            (isSpace, isAlpha, toLower)
import Data.List           (isPrefixOf)

import Core.Ast (Inline(..))

---------------------------------------------------------------
-- Help debuger in need 
import Debug.Trace (trace)

traceP :: Show a => String -> Parser a -> Parser a
traceP lbl (Parser p) = Parser $ \s ->
  case p s of
    Nothing     ->
      trace (lbl ++ " ❌ fail on: " ++ take 40 s) Nothing
    Just (x, r) ->
      trace (lbl ++ " ✅ ok: " ++ lbl ++ " -> " ++ show x 
           ++ ", rest: " ++ take 100 r ++ "...") $
      Just (x, r)

---------------------------------------------------------------



----------------------------------------------------------------
-- 1. type parser
----------------------------------------------------------------

newtype Parser a =
  Parser { runParser :: String -> Maybe (a , String) }

-- 1.1 instances (Functor ▸ Applicative ▸ Alternative)

-- Functor : transform the result if the parser succeeds
instance Functor Parser where
  fmap f (Parser p) = Parser $ \s ->
    case p s of
      Nothing        -> Nothing
      Just (x,rest)  -> Just (f x, rest)

-- Applicative : sequence two independent parsers
instance Applicative Parser where
  pure v = Parser $ \s -> Just (v , s)
  Parser pf <*> Parser px = Parser $ \s ->
    case pf s of
      Nothing       -> Nothing
      Just (f,s1)   -> case px s1 of
                         Nothing       -> Nothing
                         Just (x,s2)   -> Just (f x, s2)

-- Alternative : choice & iterators some/many
instance Alternative Parser where
  empty = Parser $ const Nothing
  Parser p1 <|> Parser p2 = Parser $ \s ->
    p1 s <|> p2 s

-- Monad : sequence two dependent parsers
instance Monad Parser where
  return = pure
  Parser p >>= f = Parser $ \s ->
    case p s of
      Nothing        -> Nothing
      Just (x,rest)  -> runParser (f x) rest


----------------------------------------------------------------
-- 2. based atoms
----------------------------------------------------------------

-- 2.1 charP : parse a single character
charP :: Char -> Parser Char
charP c = Parser $ \s -> case s of 
  []     -> Nothing
  (x:xs) -> if x == c
              then Just (c, xs)
              else Nothing

-- 2.2 stringP : parse a string
stringP :: String -> Parser String
stringP = traverse charP

-- 2.3 anyChar : parse any character
anyChar :: Parser Char
anyChar = Parser $ \s -> case s of
  []     -> Nothing
  (x:xs) -> Just (x, xs)

-- 2.4 satisfy : parse a character that satisfies a predicate
satisfy :: (Char -> Bool) -> Parser Char
satisfy p = Parser $ \s -> case s of
  []     -> Nothing
  (x:xs) -> if p x
              then Just (x, xs)
              else Nothing

-- 2.5 digit : parse a digit
digit :: Parser Char
digit = satisfy isDigit
  where
    isDigit c = c >= '0' && c <= '9'

-- 2.6 hexDigit : parse a hexadecimal digit
hexDigit :: Parser Char
hexDigit = satisfy isHexDigit
  where
    isHexDigit c = (c >= '0' && c <= '9') ||
                   (c >= 'A' && c <= 'F') ||
                   (c >= 'a' && c <= 'f')

-- 2.6 entity : parse an XML entity
entity :: Parser String
entity = charP '&' *> many (satisfy isAlpha) <* charP ';'

-- 2.7 lookAhead : parse a string without consuming it
lookAhead :: Parser a -> Parser a
lookAhead (Parser p) = Parser $ \s ->
  case p s of
    Nothing        -> Nothing
    Just (x,_)  -> Just (x, s)

-- 2.8 eof : parse the end of a file
eof :: Parser ()
eof = Parser $ \s ->
  case s of
    []          -> Just ((), [])
    ['\n']      -> Just ((), [])
    '\r':'\n':[] -> Just ((), [])
    _           -> Nothing


----------------------------------------------------------------
-- 3. combinators
----------------------------------------------------------------

-- 3.1.1 between : parse a string between two other strings
between :: Parser open -> Parser close -> Parser a -> Parser a
between open close body = open *> body <* close

-- 3.1.2 betweenConsume : parse a string between two other strings and consume the input
betweenConsume :: Parser open -> Parser close -> Parser a -> Parser a
betweenConsume open close p = do
  _ <- lookAhead open
  _ <- open
  x <- p
  _ <- lookAhead close
  _ <- close
  pure x

-- 3.4 manyTill : parse a string until another string
manyTill :: Parser a -> Parser end -> Parser [a]
manyTill p end = go
  where go = (end *> pure []) <|> ((:) <$> p <*> go)

-- 3.4.1 takeTill : parse a string until another string without consum the last string
takeTill :: Parser end -> Parser String
takeTill end = manyTill anyChar (lookAhead end)

-- 3.4.2 someTill 
someTill :: Parser a -> Parser end -> Parser [a]
someTill p end = (:) <$> p <*> manyTill p end

-- 3.5 sepBy : parse a string separated by another string
sepBy :: Parser a -> Parser sep -> Parser [a]
sepBy p sep = (:) <$> p <*> many (sep *> p) <|> pure []

-- 3.6 optional : return the result without consuming the input
optional :: Parser a -> Parser (Maybe a)
optional p = (Just <$> p) <|> pure Nothing

-- 3.7 notFollowedBy : parse a string that is not followed by another string
notFollowedBy :: Parser a -> Parser ()
notFollowedBy p = Parser $ \s ->
  case runParser p s of
    Nothing -> Just ((), s)
    Just _  -> Nothing

------------------------------------------------------------------------
-- 4. helpers
------------------------------------------------------------------------

-- trim : remove leading and trailing spaces (better for parsing title for example)
trim :: String -> String
trim = dropWhile isSpace
     . reverse
     . dropWhile isSpace
     . reverse

-- extractMeta : extract the meta data from a string (key:value) -> get the value
extractMeta :: String      -- ^ clé (“title”, “author”, “date”)
            -> String      -- ^ bloc compris entre les deux `---`
            -> Maybe String
extractMeta key raw =
  let key'   = map toLower key ++ ":"
      match  l = key' `isPrefixOf`
                 map toLower (dropWhile isSpace l)
      pick l = trim $ drop 1 $ dropWhile (/= ':') l
  in case filter match (lines raw) of
       (l:_) -> Just (pick l)
       []    -> Nothing

-- strToInline parse a string to an Inline
strToInline :: String -> [Inline]
strToInline txt = [Str txt]

------------------------------------------------------------------------
-- 5. specific atoms XML / JSON / Markdown
------------------------------------------------------------------------

-- newline : parse a newline (also windows friendly)
newline :: Parser ()
newline = () <$ (stringP "\r\n" <|> stringP "\n")

-- skipSpaces : parse spaces
skipSpaces :: Parser ()
skipSpaces = () <$ many (satisfy isSpace)

-- openTag : parse an XML tag
openTag :: String -> Parser [(String,String)]
openTag name =
  between (stringP "<" *> stringP name *> skipSpaces)
          (charP '>')
          (sepBy attr skipSpaces)
  where
    attr  = (,) <$> identifier <* charP '=' <*> quotedString
    identifier = some (satisfy isAlpha)

-- closeTag : parse a closing XML tag
closeTag :: String -> Parser ()
closeTag name = () <$ stringP ("</" ++ name ++ ">")
-- quotedString : parse a string between quotes
quotedString :: Parser String
quotedString = between (charP '"') (charP '"') (many (satisfy (/= '"')))

-- jsonKey : parse a JSON key
jsonKey :: String -> Parser ()
jsonKey k =
  () <$ stringP ("\"" ++ k ++ "\"") <* skipSpaces <* charP ':' <* skipSpaces

betweenTags :: String -> Parser a -> Parser a
betweenTags tagName parser = do
  skipSpaces
  _ <- openTag tagName
  skipSpaces
  result <- parser
  skipSpaces
  _ <- closeTag tagName
  pure result


