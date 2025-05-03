{-
-- EPITECH PROJECT, 2025
-- mypandoc
-- File description:
-- XML
-}

module Render.XML (renderXml) where

import Core.Ast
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


-- Helper function to trim trailing newlines
trimTrailingNewlines :: String -> String
trimTrailingNewlines = reverse . dropWhile (== '\n') . reverse

renderBlock :: Int -> Block -> String
renderBlock indentLevel (Para xs) =
    indent indentLevel ("<paragraph>" ++ renderInlines xs ++ "</paragraph>\n")
renderBlock indentLevel (CodeBlock lang content) =
    indent indentLevel ("<codeblock" ++ formatAttr "language" lang ++ ">\n") ++
    indent (indentLevel + 1) ("<paragraph>" ++ 
        escapeXml (trimTrailingNewlines content) ++ "</paragraph>\n") ++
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


-- Helper function to determine if space is needed between inlines
needsSpace :: Inline -> Inline -> Bool
needsSpace (Str s1) (Str s2) = not (null s1) && not (null s2) && 
                               last s1 /= ' ' && 
                               case s2 of
                                 (c:_) -> c /= ' ' &&
                                         not (last s1 `elem` ".,!?;:") &&
                                         not (c `elem` ".,!?;:")
                                 [] -> False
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
needsSpace _ _ = True

renderInlines :: [Inline] -> String
renderInlines [] = ""
renderInlines [x] = renderInline x
renderInlines (x:y:xs) = renderInline x ++
    (if needsSpace x y then " " else "") ++ renderInlines (y:xs)

renderInline :: Inline -> String
renderInline (Str s) = s
renderInline (Bold inlines) = "<bold>" ++ renderInlines inlines ++ "</bold>"
renderInline (Italic inlines) = "<italic>" ++
    renderInlines inlines ++ "</italic>"
renderInline (CodeInline s) = "<code>" ++ s ++ "</code>"
renderInline (Link text url) = "<link url=\"" ++
    url ++ "\">" ++ renderInlines text ++ "</link>"
renderInline (Image alt url) = "<image url=\"" ++
    url ++ "\">" ++ renderInlines alt ++ "</image>"
renderInline (Quote inlines) = "<quote>" ++ renderInlines inlines ++ "</quote>"
renderInline (Underline inlines) = "<underline>"
    ++ renderInlines inlines ++ "</underline>"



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
