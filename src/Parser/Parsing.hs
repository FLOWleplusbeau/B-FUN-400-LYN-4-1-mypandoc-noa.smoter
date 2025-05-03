{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Parsing –  parsing mini-framework of the lib
-}

module Parser.Parsing
    ( parserDocument
    -- , parserBlocks
    ) where

import Core.Ast
import Core.Library (traceP, Parser(..), eof)

import Parser.Markdown (mdDocument)
import Parser.Json (jsonDocument)
import Parser.XML (xmlDocument)

parserDocument :: FileType -> Parser Document
parserDocument JSON = jsonDocument
parserDocument Markdown = mdDocument <* eof
parserDocument XML = xmlDocument <* eof


