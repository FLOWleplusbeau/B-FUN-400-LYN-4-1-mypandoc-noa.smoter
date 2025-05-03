{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Rendering
-}

module Render.Rendering
    (renderDocument) where

import Core.Ast
import Render.Markdown
import Render.Json
import Render.XML

renderDocument :: Document -> FileType -> String
renderDocument doc Markdown = renderMarkdown doc
renderDocument doc XML = renderXml doc
renderDocument doc JSON = renderJson doc