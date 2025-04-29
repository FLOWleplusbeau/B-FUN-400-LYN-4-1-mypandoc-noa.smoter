module Core.Ast
  ( Document(..)
  , Header(..)
  , Block(..)
  , Inline(..)
  ) where

data Document = Document Header [Block]
  deriving (Show, Eq)

data Header   = Header { title :: [Inline]
                       , authors :: Maybe [Inline]
                       , date    :: Maybe String }
  deriving (Show, Eq)

data Block
  = Para      [Inline]
  | Section   (Maybe [Inline]) [Block]
  | CodeBlock String
  | BulletList [[Block]]
  deriving (Show, Eq)


data Inline
  = Str String
  | Subtitle [Inline] Int
  | Emph [Inline]
  | Strong [Inline]
  | Underline [Inline]
  | CodeInline String
  | Link  [Inline] String
  | Image [Inline] String
  deriving (Show, Eq)



    
