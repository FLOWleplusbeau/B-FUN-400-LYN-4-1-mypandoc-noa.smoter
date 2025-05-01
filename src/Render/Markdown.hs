{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Markdown - Markdown Rendering
-}

module Render.Markdown
    ( renderMarkdown
    ) where

import Core.Ast
import Prelude hiding (concatMap)
import Data.Maybe (fromMaybe)
import Prelude hiding (concatMap)

concatMap :: (a -> String) -> [a] -> String
concatMap f = foldr ((++) . f) ""

indent :: Int -> String -> String
indent n text = unlines $ map (replicate n ' ' ++) (lines text)

withLineBreaks :: [String] -> String
withLineBreaks = unlines . map (++ "\n")

renderMarkdown :: Document -> String
renderMarkdown (Document header blocks) =
    renderHeader header ++ "\n" ++ renderBlocks blocks

renderHeader :: Header -> String
renderHeader header =
    "---\n" ++
    "title: " ++ renderInlines (title header) ++ "\n" ++
    renderAuthor (authors header) ++
    renderDate (date header) ++
    "---"

renderAuthor :: Maybe [Inline] -> String
renderAuthor Nothing   = ""
renderAuthor (Just as) = "author: " ++ renderInlines as ++ "\n"

renderDate :: Maybe String -> String
renderDate Nothing   = ""
renderDate (Just d)  = "date: " ++ d ++ "\n"

renderBlocks :: [Block] -> String
renderBlocks = concatMap renderBlock

renderBlock :: Block -> String
renderBlock (Para inlines)             = renderInlines inlines ++ "\n\n"
renderBlock (Section level title subs) = 
    replicate level '#' ++ " " ++ renderInlinesOpt title ++
    "\n\n" ++ renderBlocks subs
renderBlock (CodeBlock content)        = 
    "```\n" ++ content ++ "```\n\n"
renderBlock (BulletList items)         = 
    concatMap renderListItem items ++ "\n"

renderListItem :: [Block] -> String
renderListItem blocks = "- " ++ indentRest (renderBlocks blocks)

indentRest :: String -> String
indentRest s = case lines s of
    []     -> ""
    (x:xs) -> x ++ concatMap ("\n  " ++) xs

renderInlines :: [Inline] -> String
renderInlines = concatMap renderInline

renderInlinesOpt :: Maybe [Inline] -> String
renderInlinesOpt = renderInlines . fromMaybe []

renderInline :: Inline -> String
renderInline (Str s)           = s
renderInline (Italic inlines)    = "*" ++ renderInlines inlines ++ "*"
renderInline (Bold inlines)  = "**" ++ renderInlines inlines ++ "**"
renderInline (Underline inlines) = "__" ++ renderInlines inlines ++ "__"
renderInline (CodeInline code) = "`" ++ code ++ "`"
renderInline (Link inlines url) = 
    "[" ++ renderInlines inlines ++ "](" ++ url ++ ")"
renderInline (Image inlines url) = 
    "![" ++ renderInlines inlines ++ "](" ++ url ++ ")"