module Main where

import System.Environment (getArgs)
import System.IO
import Tokens
import Scanner(scanTokens)
import Parser(parse)
import Interpreter(interpret)
import ParseTreeTypes

-- Main function, reads the command line arguments and runs the program
main :: IO ()
main = do
    args <- getArgs
    case args of
        [file] -> runFile file
        _ -> putStrLn "Usage: lox <file>"

-- Run the file
runFile :: FilePath -> IO ()
runFile path = do
    content <- readFile path
    let tokens = scanTokens content
    let parseResult = parse tokens 
    let result = interpret parseResult
    print result
