module Main (main) where

import Parser.Parseur (FileType(..), parseTitleOnly)
import Conf (getOpts, defaultConf, Conf(..))
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(ExitFailure))

import Data.Char (toLower)


usage :: String
usage = "USAGE: ./mypandoc -i ifile -f oformat [-o ofile] [-e iformat]\n\
        \\n\
        \\tifile path to the file to convert\n\
        \\toformat output format (xml, json, markdown)\n\
        \\tofile path to the output file\n\
        \\tiformat input format (xml, json, markdown)"


strToType :: String -> FileType
strToType s = case map toLower s of
  "markdown" -> Markdown
  "xml"      -> XML
  "json"     -> JSON
  _          -> Markdown

main :: IO ()
main =
  ( do
      args <- getArgs
      case getOpts defaultConf args of
        Nothing    -> putStrLn usage >> exitWith (ExitFailure 84)
        Just conf  -> do
          txt <- readFile (ifile conf)
          let ftype = maybe (strToType "markdown") strToType (iformat conf)
          case Parser.Parseur.parseTitleOnly ftype txt of
            Right doc -> print doc
            Left err  -> putStrLn ("Error: " ++ err)
                      >> exitWith (ExitFailure 84)
  )