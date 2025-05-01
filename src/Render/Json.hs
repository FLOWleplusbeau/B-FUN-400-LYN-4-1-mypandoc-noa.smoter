{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Json
-}


module Render.Json
    ( renderJson
    ) where

import Core.Ast
import Render.Utils (concatMap, indent)
import Data.Maybe (fromMaybe)
import Prelude hiding (concatMap)

renderJson :: Document -> String
renderJson (Document header blocks) =
    "{\n" ++
    indent 4 ("\"header\": " ++ renderHeader header ++ ",\n" ++
              "\"body\": " ++ renderBlocks blocks) ++
    "\n}"

renderHeader :: Header -> String
renderHeader header =
    "{\n" ++
    indent 4 ("\"title\": \"" ++ renderInlines (title header) ++ "\",\n" ++
              renderAuthor (authors header) ++
              renderDate (date header)) ++
    "\n}"

renderAuthor :: Maybe [Inline] -> String
renderAuthor Nothing = ""
renderAuthor (Just as) = "\"author\": \"" ++ renderInlines as ++ "\",\n"

renderDate :: Maybe String -> String
renderDate Nothing = ""
renderDate (Just d) = "\"date\": \"" ++ d ++ "\"\n"

renderBlocks :: [Block] -> String
renderBlocks [] = "[]"
renderBlocks blocks =
    "[\n" ++
    indent 4 (intercalateCommas (map renderBlockNoComma blocks)) ++
    "\n]"

-- Helper function to intercalate elements with commas
intercalateCommas :: [String] -> String
intercalateCommas [] = ""
intercalateCommas [x] = x
intercalateCommas (x:xs) = x ++ ",\n" ++ intercalateCommas xs

renderBlockNoComma :: Block -> String
renderBlockNoComma (Para inlines) =
    "[\n" ++
    indent 4 (intercalateCommas (map renderInlineJsonItem inlines)) ++
    "\n]"

renderBlockNoComma (Section level titleMaybe subBlocks) =
    "{\n" ++
    indent 4 ("\"section\": {\n" ++
              indent 4 ("\"title\": \"" ++ renderInlinesOpt titleMaybe ++ "\",\n" ++
                        "\"content\": " ++ renderBlocks subBlocks)) ++
    "\n}}"

renderBlockNoComma (CodeBlock content) =
    "{\n" ++
    indent 4 ("\"codeblock\": [\n" ++
              indent 4 ("\"" ++ escapeString content ++ "\"")) ++
    "\n]}"

renderBlockNoComma (BulletList items) =
    "{\n" ++
    indent 4 ("\"list\": [\n" ++
              indent 4 (intercalateCommas (map renderListItemNoComma items)) ++
    "\n]}")

renderListItemNoComma :: [Block] -> String
renderListItemNoComma blocks =
    "[\n" ++
    indent 4 (intercalateCommas (map renderBlockInList blocks)) ++
    "\n]"

renderBlockInList :: Block -> String
renderBlockInList (Para inlines) =
    "[\n" ++ 
    indent 4 (intercalateCommas (map renderInlineJsonItem inlines)) ++
    "\n]"
renderBlockInList other = renderBlockNoComma other

renderInlineJsonItem :: Inline -> String
renderInlineJsonItem (Str s) = "\"" ++ escapeString s ++ "\""
renderInlineJsonItem inline = renderCompactInline inline

-- Simplified rendering for inline elements to match syntaxe.json format
renderCompactInline :: Inline -> String
renderCompactInline (Bold inlines) = "{ \"bold\": \"" ++ renderInlines inlines ++ "\" }"
renderCompactInline (Italic inlines) = "{ \"italic\": \"" ++ renderInlines inlines ++ "\" }"
renderCompactInline (Underline inlines) = "{ \"underline\": \"" ++ renderInlines inlines ++ "\" }"
renderCompactInline (CodeInline code) = "{ \"code\": \"" ++ escapeString code ++ "\" }"
renderCompactInline (Link inlines url) = 
    "{ \"link\": { \"url\": \"" ++ escapeString url ++ "\", \"content\": [\"" ++ 
    renderInlines inlines ++ "\"] } }"
renderCompactInline (Image inlines url) = 
    "{ \"image\": { \"url\": \"" ++ escapeString url ++ "\", \"alt\": [\"" ++ 
    renderInlines inlines ++ "\"] } }"
renderCompactInline _ = "\"unknown\""

renderInlines :: [Inline] -> String
renderInlines = concatMap renderInline

renderInlinesOpt :: Maybe [Inline] -> String
renderInlinesOpt = renderInlines . fromMaybe []

renderInline :: Inline -> String
renderInline (Str s) = escapeString s
renderInline inline = renderInlineContent inline

renderInlineContent :: Inline -> String
renderInlineContent (Str s) = escapeString s
renderInlineContent inline = renderInline inline

-- Escape special characters in strings
escapeString :: String -> String
escapeString = concatMap escapeChar
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c = [c]