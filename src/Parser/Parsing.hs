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
import Core.Library (traceP, Parser(..), eof, openTag, closeTag)

import Parser.Markdown (mdHeader, mdBlocks)
-- import Parser.Json (jsonHeader, jsonBlocks)
import Parser.XML (xmlDocument, xmlHeader, xmlBlocks)

parserDocument :: FileType -> Parser Document
parserDocument XML = xmlDocument <* eof
parserDocument typeF = Document <$> parserHeader typeF
                                <*> parserBlocks typeF
                                <* eof

parserHeader :: FileType -> Parser Header
parserHeader Markdown = mdHeader
parserHeader XML      = xmlHeader
-- parserHeader JSON     = jsonHeader

parserBlocks :: FileType -> Parser [Block]
parserBlocks Markdown = mdBlocks
parserBlocks XML      = xmlBlocks
-- parserBlocks JSON     = jsonBlocks
