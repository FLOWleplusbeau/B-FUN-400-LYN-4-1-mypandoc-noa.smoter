{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Ast - Abstract Syntax Tree 
-}

module Core.Ast
  ( FileType(..)
  , Document(..)
  , Header(..)
  , Block(..)
  , Inline(..)
  ) where


data FileType = Markdown | XML | JSON
  deriving (Show, Eq)

data Document = Document Header [Block]
  deriving (Show, Eq)

data Header   = Header { title :: [Inline]
                       , authors :: Maybe [Inline]
                       , date    :: Maybe String }
  deriving (Show, Eq)

data Block
  = Para      [Inline]
  | Section   Int (Maybe [Inline]) [Block]
  | CodeBlock String String
  | BulletList Int [[Block]]
  deriving (Show, Eq)


data Inline
  = Str String
  | Bold [Inline]
  | Italic [Inline]
  | Underline [Inline]
  | CodeInline String
  | Link  [Inline] String
  | Image [Inline] String
  | Quote [Inline]
  deriving (Show, Eq)
