{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Markdown - Markdown Rendering
-}

module Main (main) where

import Conf (getOpts, defaultConf, Conf(..))
import Parser.Parsing(parserDocument)
import Core.Ast (Document)
import Render.Rendering(renderDocument)
import Core.Library (runParser)

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(ExitFailure))
import Control.Exception (catch, IOException)
import System.IO.Error (isDoesNotExistError)

usage :: String
usage = "USAGE: ./mypandoc -i ifile -f oformat [-o ofile] [-e iformat]\n\
        \\n\
        \\tifile path to the file to convert\n\
        \\toformat output format (xml, json, markdown)\n\
        \\tofile path to the output file\n\
        \\tiformat input format (xml, json, markdown)"

-- Gère l'erreur d'argument
handleArgError :: IO a
handleArgError = putStrLn usage >> exitWith (ExitFailure 84)

-- Gère l'erreur de fichier
handleFileError :: IOException -> IO ()
handleFileError e =
    putStrLn ("Error: " ++ show e) >>
    exitWith (ExitFailure 84)

-- Affiche le résultat du parsing
displayResult :: Document -> Conf -> IO ()
displayResult doc conf =
  let renderedOutput = renderDocument doc (oformat conf)
  in case ofile conf of
       Just filePath -> (writeFile filePath renderedOutput) 
        `catch` handleFileError
       Nothing       -> putStrLn renderedOutput


-- Gère l'erreur de parsing
handleParseError :: IO a
handleParseError = putStrLn "Parse error" >> exitWith (ExitFailure 84)

-- Traite le document en fonction de la configuration
processDocument :: Conf -> IO ()
processDocument conf = do
  txt <- readFile (ifile conf)
  let parser = parserDocument (iformat conf)
  case runParser parser txt of
    Just (doc, _) -> displayResult doc conf
    Nothing       -> handleParseError

-- Fonction principale
main :: IO ()
main = do
  args <- getArgs
  case getOpts defaultConf args of
    Nothing   -> handleArgError
    Just conf -> processDocument conf
