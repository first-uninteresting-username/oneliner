module Main where

import GHC.IO.Encoding (mkTextEncoding, setLocaleEncoding)
import Oneliner (oneline)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetEncoding, stderr, stdin, stdout)

main :: IO ()
main = do
    -- Pass bytes that are not valid UTF-8 through unchanged.
    encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
    setLocaleEncoding encoding
    mapM_ (`hSetEncoding` encoding) [stdin, stdout, stderr]

    args <- getArgs
    path <- case args of
        [path] -> pure path
        _ -> die "usage: oneliner PATH (use - for standard input)"

    contents <- if path == "-" then getContents else readFile path
    case oneline contents of
        Left err -> die $ path ++ ":" ++ err
        Right output -> putStrLn output
