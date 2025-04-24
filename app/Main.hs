module Main (main) where
import Conf (getOpts, defaultConf)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode(ExitFailure))

usage :: String
usage = "USAGE: ./imageCompressor -n N -l L -f F\n\
        \\n\
        \\tN number of colors in the final image\n\
        \\tL convergence limit\n\
        \\tF path to the file containing the colors of the pixels"

main :: IO ()
main = do
    args <- getArgs
    let pConf = getOpts defaultConf args
    case pConf of
        Just conf -> print conf
        Nothing -> putStrLn usage >> exitWith (ExitFailure 84)