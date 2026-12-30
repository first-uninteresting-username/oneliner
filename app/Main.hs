module Main where

import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
    args <- getArgs
    path <- case args of
        [path] -> pure path
        _ -> die "usage: oneliner PATH"

    contents <- readFile path
    putStrLn contents
