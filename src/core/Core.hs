{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Core  –  parsing mini-framework (instances + atomes génériques)
-}

----------------------------------------------------------------
-- MODULE EXPORTS
----------------------------------------------------------------
module Core.Core
  ( ---------------------------  type & runner
    Parser(..)                -- expose le constructeur et runParser
  , runParser
    ---------------------------  atomes de base
  , charP, stringP, anyChar, satisfy
    ---------------------------  combinateurs génériques
  , between, manyTill, takeTill, sepBy
    ---------------------------  utilitaires communs
  , newline, skipSpaces
    ---------------------------  atomes spécifiques XML / JSON
  , openTag, closeTag
  , quotedString, jsonKey
  ) where

----------------------------------------------------------------
-- IMPORTS
----------------------------------------------------------------
import Control.Applicative (Alternative(..), many, some, (<|>))
import Data.Char            (isSpace, isAlpha)

----------------------------------------------------------------
-- 0 · TYPE DE BASE
----------------------------------------------------------------
newtype Parser a =
  Parser { runParser :: String -> Maybe (a , String) }

----------------------------------------------------------------
-- 1 · INSTANCES  (Functor ▸ Applicative ▸ Alternative)
----------------------------------------------------------------
-- Functor : transformer le résultat si le parseur réussit
instance Functor Parser where
  fmap f (Parser p) = Parser $ \s ->
    case p s of
      Nothing        -> Nothing
      Just (x,rest)  -> Just (f x, rest)

-- Applicative : séquencer deux parseurs indépendants
instance Applicative Parser where
  pure v = Parser $ \s -> Just (v , s)
  Parser pf <*> Parser px = Parser $ \s ->
    case pf s of
      Nothing       -> Nothing
      Just (f,s1)   -> case px s1 of
                         Nothing       -> Nothing
                         Just (x,s2)   -> Just (f x, s2)

-- Alternative : choix & itérateurs some/many
instance Alternative Parser where
  empty = Parser $ const Nothing
  Parser p1 <|> Parser p2 = Parser $ \s ->
    p1 s <|> p2 s               

-- Monad : séquencer deux parseurs dépendants
instance Monad Parser where
  return = pure
  Parser p >>= f = Parser $ \s ->
    case p s of
      Nothing        -> Nothing
      Just (x,rest)  -> runParser (f x) rest
----------------------------------------------------------------
-- 2 · ATOMES DE CARACTÈRE
----------------------------------------------------------------
charP :: Char -> Parser Char
charP c = Parser $ \s -> case s of 
  (x:xs) | x == c -> Just (c , xs)
  _               -> Nothing

stringP :: String -> Parser String
stringP = traverse charP

anyChar :: Parser Char
anyChar = Parser $ \s -> case s of
  (x:xs) -> Just (x , xs)
  []     -> Nothing

satisfy :: (Char -> Bool) -> Parser Char
satisfy p = Parser $ \s -> case s of
  (x:xs) | p x -> Just (x , xs)
  _            -> Nothing

----------------------------------------------------------------
-- 3 · COMBOS GÉNÉRIQUES (réutilisables partout)
----------------------------------------------------------------
between :: Parser open -> Parser close -> Parser a -> Parser a
between open close body = open *> body <* close

manyTill :: Parser a -> Parser end -> Parser [a]
manyTill p end = go
  where go = (end *> pure []) <|> ((:) <$> p <*> go)

takeTill :: Parser end -> Parser String
takeTill end = manyTill anyChar end

sepBy :: Parser a -> Parser sep -> Parser [a]
sepBy p sep = (:) <$> p <*> many (sep *> p) <|> pure []

----------------------------------------------------------------
-- 4 · UTILITAIRES SIMPLES
----------------------------------------------------------------
newline :: Parser Char
newline = charP '\n'

skipSpaces :: Parser ()
skipSpaces = () <$ many (satisfy isSpace)

----------------------------------------------------------------
-- 5 · ATOMES XML
----------------------------------------------------------------

openTag :: String -> Parser [(String,String)]
openTag name =
  between (stringP "<" *> stringP name *> skipSpaces)
          (charP '>')
          (sepBy attr skipSpaces)
  where
    attr  = (,) <$> identifier <* charP '=' <*> quotedString
    identifier = some (satisfy isAlpha)

-- </tag>
closeTag :: String -> Parser ()
closeTag name = () <$ stringP ("</" ++ name ++ ">")

----------------------------------------------------------------
-- 6 · ATOMES JSON
----------------------------------------------------------------
quotedString :: Parser String
quotedString =
  between (charP '"') (charP '"') (many charOrEsc)
  where
    charOrEsc = satisfy (\c -> c /= '"' && c /= '\\')
             <|> (charP '\\' *> esc)
    esc       =  ('"'  <$ charP '"')
             <|> ('\\' <$ charP '\\')
             <|> ('n'  <$ charP 'n')

jsonKey :: String -> Parser ()
jsonKey k =
  () <$ stringP ("\"" ++ k ++ "\"") <* skipSpaces <* charP ':' <* skipSpaces