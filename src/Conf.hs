{-
-- EPITECH PROJECT, 2025
-- B-FUN-400-LYN-4-1-mypandoc-noa.smoter
-- File description:
-- Conf
-}

module Conf(
    defaultConf
    ,getOpts
    ,Conf
    ,MConf
    ,ifile
    ,oformat
    ,ofile
    ,iformat
) where

import Core.Ast (FileType(..))
import Data.Char (toLower)

data MConf = MConf
  { mifile :: Maybe String
  , moformat :: Maybe String
  , mofile :: Maybe String
  , miformat :: Maybe String
  } deriving (Show)

data Conf = Conf
  { ifile :: String
  , oformat :: FileType
  , ofile :: Maybe String
  , iformat :: FileType
  } deriving (Show)

defaultConf :: MConf
defaultConf = MConf {
    mifile = Nothing,
    moformat = Nothing,
    mofile = Nothing,
    miformat = Nothing
}

strToType :: String -> Maybe FileType
strToType s = case map toLower s of
  "md"       -> Just Markdown
  "markdown" -> Just Markdown
  "xml"      -> Just XML
  "json"     -> Just JSON
  _          -> Nothing

parseFileType :: String -> String
parseFileType filename = reverse (takeWhile (/= '.') (reverse filename))

validateIfile :: Maybe String -> Bool
validateIfile (Just _)  = True
validateIfile Nothing   = False

validateOformat:: Maybe String -> Bool
validateOformat (Just string) =
    case strToType string of
        Just _  -> True
        Nothing -> False
validateOformat Nothing = False

-- Extrait le format d'entrée à partir de la configuration
getInputFormat :: MConf -> String -> Maybe String
getInputFormat conf i = case miformat conf of
    Just string -> Just string
    Nothing     -> Just (parseFileType i)

-- Construit la configuration finale à partir des valeurs extraites
buildConf :: String -> FileType -> Maybe String -> FileType -> Conf
buildConf i ot outputFile it =
    Conf { ifile = i, oformat = ot, ofile = outputFile, iformat = it }

-- Valide et construit la configuration
validate :: MConf -> Maybe Conf
validate conf =
    if validateIfile (mifile conf) && validateOformat (moformat conf)
    then do
        i <- mifile conf
        ofo <- moformat conf
        ifo <- getInputFormat conf i
        ot <- strToType ofo
        it <- strToType ifo
        return $ buildConf i ot (mofile conf) it
    else Nothing

getOpts :: MConf -> [String] -> Maybe Conf
getOpts conf [] = validate conf
getOpts conf [_] = getOpts conf []
getOpts conf (x1:x2:xs) = case x1 of
    "-i"   -> getOpts (conf {mifile = Just x2}) xs
    "-f"   -> getOpts (conf {moformat = Just x2}) xs
    "-o"   -> getOpts (conf {mofile = Just x2}) xs
    "-e"   -> getOpts (conf {miformat = Just x2}) xs
    _      -> getOpts conf xs
