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

data MConf = MConf
  { mifile :: Maybe String
  , moformat :: Maybe String
  , mofile :: Maybe String
  , miformat :: Maybe String
  } deriving (Show)

data Conf = Conf
  { ifile :: String
  , oformat :: String
  , ofile :: Maybe String
  , iformat :: Maybe String
  } deriving (Show)

defaultConf :: MConf
defaultConf = MConf {
    mifile = Nothing,
    moformat = Nothing,
    mofile = Nothing,
    miformat = Nothing
}

validateIfile :: Maybe String -> Bool
validateIfile (Just _)  = True
validateIfile Nothing   = False

validateOformat:: Maybe String -> Bool
validateOformat (Just _) = True
validateOformat Nothing  = False

validate :: MConf -> Maybe Conf
validate conf =
    if validateIfile (mifile conf) && validateOformat (moformat conf)
    then do
        i <- mifile conf
        f <- moformat conf
        return Conf { ifile = i, oformat = f, ofile = mofile conf, iformat = miformat conf}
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
