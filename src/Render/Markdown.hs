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

-- Helper function to determine if space is needed between inlines
needsSpace :: Inline -> Inline -> Bool
needsSpace (Str s1) (Str s2) = not (null s1) && not (null s2) && 
                               last s1 /= ' ' && 
                               (case s2 of
                                 (c:_) -> c /= ' ' && not (c `elem` ".,!?;:")
                                 [] -> False) &&
                               not (last s1 `elem` ".,!?;:")
needsSpace (Str s1) _ = not (null s1) && last s1 /= ' ' &&
                       not (last s1 `elem` ".,!?;:")
needsSpace _ (Str s2) = case s2 of
                         (c:_) -> c /= ' ' && not (c `elem` ".,!?;:")
                         [] -> False
needsSpace (Bold _) (Bold _) = False
needsSpace (Italic _) (Italic _) = False
needsSpace (CodeInline _) (CodeInline _) = False
needsSpace (Link _ _) (Link _ _) = False
needsSpace (Image _ _) (Image _ _) = False
needsSpace (Quote _) (Quote _) = False
needsSpace (Underline _) (Underline _) = False
needsSpace _ _ = True