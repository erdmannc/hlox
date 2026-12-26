module Main where

import Config (defaultConfig)
import Interpreter (interpret)
import Interpreter.Value (emptyEnv)
import Repl (repl)
import System.Environment (getArgs)
import System.Exit (exitFailure)

-- main function that either runs the file with the given name or starts a REPL
main :: IO ()
main = do
  args <- getArgs
  -- TODO: parse from commandline args
  let config = defaultConfig
  env <- emptyEnv config
  case args of
    [] -> repl config env
    [fname] -> do
      content <- readFile fname
      res <- interpret config fname content env
      either (\err -> putStrLn err >> exitFailure) return res
    _ -> usage >> exitFailure

usage :: IO ()
usage = putStrLn "usage: hlox <filename>"
