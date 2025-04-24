module Main (main) where
import Conf (getOpts, defaultConf)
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
    let pConf = getOpts defaultConf args
    case pConf of
        Just conf -> print conf
        Nothing -> putStrLn usage >> exitWith (ExitFailure 84)