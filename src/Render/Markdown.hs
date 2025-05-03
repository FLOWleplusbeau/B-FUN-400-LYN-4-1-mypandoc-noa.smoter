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
import Render.Utils
import Data.Maybe (fromMaybe)

renderMarkdown :: Document -> String
renderMarkdown (Document header blocks) =
    renderHeader header ++ "\n" ++ renderBlocks blocks

renderHeader :: Header -> String
renderHeader header =
    "---\n" ++
    "title: " ++ renderInlines (title header) ++ "\n" ++
    renderAuthor (authors header) ++
    renderDate (date header) ++
    "---\n"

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
renderBlock (Section level titleInlines subs) =
    replicate level '#' ++ " " ++ renderInlinesOpt titleInlines ++
    "\n\n" ++ renderBlocks subs
renderBlock (CodeBlock lang content) =
    "```" ++ lang ++ "\n" ++ content ++ "```\n\n"
renderBlock (BulletList indent items)         =
    concatMap (renderListItem indent) items ++ "\n"

renderListItem :: Int -> [Block] -> String
renderListItem indent blocks =
    replicate indent ' ' ++ "- " ++ indentRest (renderBlocks blocks)

indentRest :: String -> String
indentRest s = case lines s of
    []     -> ""
    (x:xs) -> x ++ concatMap ("\n" ++) xs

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
renderInline (Quote inlines) = "> " ++ renderInlines inlines