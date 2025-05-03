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
import Data.Maybe (fromMaybe, isJust)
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
    indent 4 ("\"title\": \"" ++ renderInlines (title header) ++ "\"" ++
              (if hasMoreFields header then ",\n" else "\n") ++
              renderAuthor (authors header) ++
              renderDate (date header)) ++
    "}"

hasMoreFields :: Header -> Bool
hasMoreFields header = isJust (authors header) || isJust (date header)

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
    indent 4 (intercalateCommas (map renderBlock blocks)) ++
    "\n]"

-- Helper function to intercalate elements with commas
intercalateCommas :: [String] -> String
intercalateCommas [] = ""
intercalateCommas [x] = x
intercalateCommas (x:xs) = x ++ ",\n" ++ intercalateCommas xs

-- Helper function to trim trailing newlines
trimTrailingNewlines :: String -> String
trimTrailingNewlines = reverse . dropWhile (== '\n') . reverse

renderBlock :: Block -> String
renderBlock (Para inlines) =
    "[\n" ++
    indent 4 (intercalateCommas (map renderInlineJsonItem inlines)) ++
    "\n]"

renderBlock (Section _level titleMaybe subBlocks) =
    "{\n" ++
    indent 4 ("\"section\": {\n" ++
        indent 4 ("\"title\": \"" ++
                renderInlinesOpt titleMaybe ++ 
                "\",\n" ++
                "\"content\": " ++
                renderBlocks subBlocks) ++
        "\n}") ++
    "\n}"

renderBlock (CodeBlock _ content) =
    "{\n" ++
    indent 4 ("\"codeblock\": [\n" ++
              indent 4 ("[\"" ++ escapeString
              (trimTrailingNewlines content) ++
              "\"]") ++
              "\n]") ++
    "\n}"

renderBlock (BulletList _ items) =
    "{\n" ++
    indent 4 ("\"list\": [\n" ++
        indent 4 (intercalateCommas (map renderListItem items)) ++ "\n]") ++
    "\n}"

renderListItem :: [Block] -> String
renderListItem blocks =
    "[\n" ++
    indent 4 (intercalateCommas (map renderBlockInList blocks)) ++
    "]"

renderBlockInList :: Block -> String
renderBlockInList (Para inlines) =
    "[\n" ++
    indent 4 (intercalateCommas (map renderInlineJsonItem inlines)) ++
    "]"
renderBlockInList other = renderBlock other

renderInlineJsonItem :: Inline -> String
renderInlineJsonItem (Str s) = "\"" ++ escapeString s ++ "\""
renderInlineJsonItem inline = renderCompactInline inline

-- Helper function to insert space between objects
needsSpace :: String -> String -> Bool
needsSpace s1 s2 = not (null s1) && not (null s2) && 
                   last s1 /= ' ' && last s1 /= '\n' && head s2 /= ' '

-- Simplified rendering for inline elements to match syntaxe.json format
renderCompactInline :: Inline -> String
renderCompactInline (Bold inlines) =
    "{\n    \"bold\": \"" ++ renderInlines inlines ++ "\"\n}"
renderCompactInline (Italic inlines) =
    "{\n    \"italic\": \"" ++ renderInlines inlines ++ "\"\n}"
renderCompactInline (Underline inlines) =
    "{\n    \"underline\": \"" ++ renderInlines inlines ++ "\" \n}"
renderCompactInline (CodeInline code) =
    "{\n    \"code\": \"" ++ escapeString code ++ "\"\n}"
renderCompactInline (Link inlines url) = renderLink inlines url
renderCompactInline (Image inlines url) = renderImage inlines url
renderCompactInline (Quote inlines) =
    "{\n    \"quote\": \"" ++ renderInlines inlines ++ "\"\n}"
renderCompactInline (Str s) = "\"" ++ escapeString s ++ "\""

renderLink :: [Inline] -> String -> String
renderLink inlines url =
    "{\n" ++
    indent 4 ("\"link\": {\n" ++
        indent 4 ("\"url\": \"" ++ escapeString url ++ "\",\n" ++
                "\"content\": [\"" ++ renderInlines inlines ++ "\"]") ++
        "}") ++
    "}"

renderImage :: [Inline] -> String -> String
renderImage inlines url =
    "{\n" ++
    indent 4 ("\"image\": {\n" ++
        indent 4 ("\"url\": \"" ++ escapeString url ++ "\",\n" ++
                "\"alt\": [\"" ++ renderInlines inlines ++ "\"]") ++
        "}") ++
    "}"

renderInlines :: [Inline] -> String
renderInlines [] = ""
renderInlines [x] = renderInline x
renderInlines (x:y:xs) = renderInline x ++
    (if needsSpaceInline x y then " " else "") ++ renderInlines (y:xs)

renderInline :: Inline -> String
renderInline (Str s) = s
renderInline (Bold inlines) = "{\"bold\": " ++ renderInlines inlines ++ "}"
renderInline (Italic inlines) = "{\"italic\": " ++ renderInlines inlines ++ "}"
renderInline (CodeInline s) = "{\"code\": " ++ s ++ "}"
renderInline (Link text url) = "{\"link\": {\"text\": " ++
    renderInlines text ++ ", \"url\": " ++ url ++ "}}"
renderInline (Image alt url) = "{\"image\": {\"alt\": "
    ++ renderInlines alt ++ ", \"url\": " ++ url ++ "}}"
renderInline (Quote inlines) = "{\"quote\": " ++ renderInlines inlines ++ "}"

-- Helper function to determine if space is needed between inlines
needsSpaceInline :: Inline -> Inline -> Bool
needsSpaceInline (Str s1) (Str s2) = not (null s1) && not (null s2) && 
                                    last s1 /= ' ' && head s2 /= ' ' &&
                                    not (last s1 `elem` ".,!?;:") &&
                                    not (head s2 `elem` ".,!?;:")
needsSpaceInline (Str s1) _ = not (null s1) && last s1 /= ' ' &&
                             not (last s1 `elem` ".,!?;:")
needsSpaceInline _ (Str s2) = not (null s2) && head s2 /= ' ' &&
                             not (head s2 `elem` ".,!?;:")
needsSpaceInline (Bold _) (Bold _) = False
needsSpaceInline (Italic _) (Italic _) = False
needsSpaceInline (CodeInline _) (CodeInline _) = False
needsSpaceInline (Link _ _) (Link _ _) = False
needsSpaceInline (Image _ _) (Image _ _) = False
needsSpaceInline (Quote _) (Quote _) = False
needsSpaceInline _ _ = True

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

renderInlinesOpt :: Maybe [Inline] -> String
renderInlinesOpt = renderInlines . fromMaybe []