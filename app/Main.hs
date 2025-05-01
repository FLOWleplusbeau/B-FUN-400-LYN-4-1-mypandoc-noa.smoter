{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Markdown - Markdown Rendering
-}

module Main (main) where

import Conf (getOpts, defaultConf, Conf(..))
import Parser.Parsing(parserDocument)
import Render.Rendering(renderDocument)
import Core.Ast (FileType(..))
import Core.Library (runParser)

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(ExitFailure))

usage :: String
usage = "USAGE: ./mypandoc -i ifile -f oformat [-o ofile] [-e iformat]\n\
        \\n\
        \\tifile path to the file to convert\n\
        \\toformat output format (xml, json, markdown)\n\
        \\tofile path to the output file\n\
        \\tiformat input format (xml, json, markdown)"

main :: IO ()
main = do
  args <- getArgs
  case getOpts defaultConf args of
    Nothing   -> putStrLn usage >> exitWith (ExitFailure 84)
    Just conf -> do
      txt <- readFile (ifile conf)                -- contenu du fichier
      let parser = parserDocument (iformat conf)  -- Parser Document
      case runParser parser txt of                -- >>> Maybe (Document,String)
        Just (doc, _) -> putStrLn (renderDocument doc (oformat conf) )
        Nothing       -> putStrLn "Parse error"  -- échec : code 84
               >> exitWith (ExitFailure 84)