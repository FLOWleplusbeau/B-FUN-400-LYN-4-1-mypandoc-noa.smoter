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
renderBlock (BulletList indentLevel items)         =
    concatMap (renderListItem indentLevel) items ++ "\n"

renderListItem :: Int -> [Block] -> String
renderListItem indentLevel blocks =
    replicate indentLevel ' ' ++ "- " ++ indentRest (renderBlocks blocks)

indentRest :: String -> String
indentRest s = case lines s of
    []     -> ""
    (x:xs) -> x ++ concatMap ("\n" ++) xs

renderInlines :: [Inline] -> String
renderInlines [] = ""
renderInlines [x] = renderInline x
renderInlines (x:y:xs) = renderInline x ++
    (if needsSpace x y then " " else "") ++ renderInlines (y:xs)

renderInlinesOpt :: Maybe [Inline] -> String
renderInlinesOpt = renderInlines . fromMaybe []

renderInline :: Inline -> String
renderInline (Str s) = s
renderInline (Bold inlines) = "**" ++ renderInlines inlines ++ "**"
renderInline (Italic inlines) = "*" ++ renderInlines inlines ++ "*"
renderInline (CodeInline s) = "`" ++ s ++ "`"
renderInline (Link text url) = "[" ++ renderInlines text ++ "](" ++ url ++ ")"
renderInline (Image alt url) = "![" ++ renderInlines alt ++ "](" ++ url ++ ")"
renderInline (Quote inlines) = "> " ++ renderInlines inlines
renderInline (Underline inlines) = "__" ++ renderInlines inlines ++ "__"

-- Helper function to get the last character of a rendered inline (simplified)
inlineLastChar :: Inline -> Maybe Char
inlineLastChar (Str s) | not (null s) = Just (last s)
inlineLastChar (Bold is) | not (null is) = inlineLastChar (last is)
inlineLastChar (Italic is) | not (null is) = inlineLastChar (last is)
inlineLastChar (Underline is) | not (null is) = inlineLastChar (last is)
inlineLastChar (CodeInline _) = Just '`' -- Rendered as `...`
inlineLastChar (Link _ url) | not (null url) = Just ')' -- Rendered as [...] (...)
inlineLastChar (Image _ url) | not (null url) = Just ')' -- Rendered as ![...] (...)
inlineLastChar (Quote is) | not (null is) = inlineLastChar (last is)
inlineLastChar _ = Nothing

-- Helper function to get the first character of a rendered inline (simplified)
inlineFirstChar :: Inline -> Maybe Char
inlineFirstChar (Str (c:_)) = Just c
inlineFirstChar (Bold (i:_)) = inlineFirstChar i
inlineFirstChar (Italic (i:_)) = inlineFirstChar i
inlineFirstChar (Underline (i:_)) = inlineFirstChar i
inlineFirstChar (CodeInline _) = Just '`' -- Rendered as `...`
inlineFirstChar (Link _ _) = Just '[' -- Rendered as [...] (...)
inlineFirstChar (Image _ _) = Just '!' -- Rendered as ![...] (...)
inlineFirstChar (Quote _) = Just '>' -- Rendered as > ...
inlineFirstChar _ = Nothing

-- Helper function to determine if space is needed between inlines
needsSpace :: Inline -> Inline -> Bool
needsSpace x y = case (inlineLastChar x, inlineFirstChar y) of
    (Just lastX, Just firstY) ->
        lastX /= ' ' &&                 -- Don't add space if first ends with space
        firstY /= ' ' &&                -- Don't add space if second starts with space
        not (lastX `elem` "([{\"'`") && -- Don't add space if first ends with opening bracket/quote
        not (firstY `elem` ")]}\"'`.,!?;:") -- Don't add space if second starts with closing bracket/quote/punctuation
    _ -> False -- If can't determine chars, default to no space