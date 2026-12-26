module Main where

import Interpreter (interpret)
import Interpreter.Value (emptyEnv)
import Options (Command (..), parseArgs, usage)
import Repl (repl)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStr, stderr)

-- main function that either runs the file with the given name or starts a REPL
main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> hPutStr stderr (err ++ "\n" ++ usage) >> exitFailure
    Right ShowHelp -> putStr usage
    Right (Run config file) -> do
      env <- emptyEnv config
      case file of
        Nothing -> repl config env
        Just fname -> do
          content <- readFile fname
          res <- interpret config fname content env
          either (\err -> putStrLn err >> exitFailure) return res
