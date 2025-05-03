{-
-- EPITECH PROJECT, 2025
-- mypandoc
-- File description:
-- XML
-}

module Render.XML (renderXml) where

import Core.Ast
import Data.Maybe (fromMaybe)
import Prelude hiding (concatMap)

indent :: Int -> String -> String
indent n s = replicate (n * 4) ' ' ++ s

concatMap :: (a -> String) -> [a] -> String
concatMap f = foldr ((++) . f) ""

renderXml :: Document -> String
renderXml (Document h b) =
    "<document>\n" ++
    renderHeader 1 h ++
    indent 1 "<body>\n" ++
    concatMap (renderBlock 2) b ++
    indent 1 "</body>\n" ++
    "</document>"


renderHeader :: Int -> Header -> String
renderHeader indentLevel (Header t a d) =
    indent indentLevel ("<header title=\"" ++ renderInlines t ++ "\">\n") ++
    maybe "" (\as -> indent (indentLevel + 1)
        ("<author>" ++ renderInlines as ++ "</author>\n")) a ++
    maybe "" (\dateStr -> indent (indentLevel + 1)
        ("<date>" ++ escapeXml dateStr ++ "</date>\n")) d ++
    indent indentLevel "</header>\n"


renderBlock :: Int -> Block -> String
renderBlock indentLevel (Para xs) =
    indent indentLevel ("<paragraph>" ++ renderInlines xs ++ "</paragraph>\n")
renderBlock indentLevel (CodeBlock lang content) =
    indent indentLevel ("<codeblock" ++ formatAttr "language" lang ++ ">") ++
    (unlines $ map (indent $ indentLevel + 1) $
        lines $ escapeXml content) ++ "\n" ++
    indent indentLevel "</codeblock>\n"
renderBlock indentLevel (Section _level sectitle blocks) =
    indent indentLevel ("<section" ++ formatTitle sectitle ++ ">\n") ++
    concatMap (renderBlock (indentLevel + 1)) blocks ++
    indent indentLevel "</section>\n"
renderBlock indentLevel (BulletList _ items) =
    indent indentLevel "<list>\n" ++
    concatMap (renderListItem (indentLevel + 1)) items ++
    indent indentLevel "</list>\n"


renderListItem :: Int -> [Block] -> String
renderListItem indentLevel blocks =
    concatMap (renderBlock indentLevel) blocks


renderInlines :: [Inline] -> String
renderInlines = concatMap renderInline

renderInline :: Inline -> String
renderInline (Str t) = escapeXml t
renderInline (Italic xs) = "<italic>" ++ renderInlines xs ++ "</italic>"
renderInline (Bold xs) = "<bold>" ++ renderInlines xs ++ "</bold>"
renderInline (Underline xs) = "<underline>"
    ++ renderInlines xs ++ "</underline>"
renderInline (CodeInline c) = "<code>" ++ escapeXml c ++ "</code>"
renderInline (Link xs u) = "<link url=\""
    ++ escapeXml u ++ "\">" ++ renderInlines xs ++ "</link>"
renderInline (Image xs src) = "<image url=\"" ++ escapeXml src
    ++ "\">" ++ renderInlines xs ++ "</image>"
renderInline (Quote xs) = "<blockquote>" ++ renderInlines xs ++ "</blockquote>"



formatTitle :: Maybe [Inline] -> String
formatTitle Nothing    = " title=\"\""
formatTitle (Just t) = " title=\"" ++ renderInlines t ++ "\""

formatAttr :: String -> String -> String
formatAttr _ "" = ""
formatAttr name value = " " ++ name ++ "=\"" ++ escapeXml value ++ "\""

escapeXml :: String -> String
escapeXml = concatMap escapeChar
  where
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '&' = "&amp;"
    escapeChar '"' = "&quot;"
    escapeChar '\'' = "&apos;"
    escapeChar c = [c]
