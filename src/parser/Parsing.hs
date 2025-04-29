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
import Core.Library (traceP ,Parser(..), eof)

import Parser.Markdown
import Parser.Json
import Parser.XML

-- parserDocument :: FileType -> Parser Document
-- parserDocument typeF = Document  <$> parserHeader typeF
--                                 -- <*> parserBlocks typeF
--                                 <* eof

parserDocument :: FileType -> Parser Document
parserDocument typeF = traceP "Document" $
    Document  <$> parserHeader typeF
                                <*> pure []
                                -- <* eof

parserHeader :: FileType -> Parser Header
parserHeader Markdown = traceP "Header" $ mdHeader
-- parserHeader XML      = xmlHeader
-- parserHeader JSON     = jsonHeader
-- parserHeader _ = fail "Unknown file type"


-- parserBlocks :: FileType -> Parser [Block]
-- parserBlocks Markdown = many mdBlock <* eof
-- parserBlocks XML      = many xmlBlock <* eof
-- parserBlocks JSON     = many jsonBlock <* eof
-- parserBlocks _ = fail "Unknown file type"
