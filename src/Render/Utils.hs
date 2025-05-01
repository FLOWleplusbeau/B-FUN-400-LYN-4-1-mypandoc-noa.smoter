{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Utils
-}

module Render.Utils
    (concatMap
    ,indent
    ,withLineBreaks) where

import Prelude hiding (concatMap)

concatMap :: (a -> String) -> [a] -> String
concatMap f = foldr ((++) . f) ""

indent :: Int -> String -> String
indent n text = unlines $ map (replicate n ' ' ++) (lines text)

withLineBreaks :: [String] -> String
withLineBreaks = unlines . map (++ "\n")