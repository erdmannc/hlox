module Main where

import Config (Config, defaultConfig)
import Error (ppError, runtimeError)
import Interpreter.Expr (eval)
import Interpreter.Stmt (runProgram)
import Interpreter.Value (Env, ExcFlow (..), emptyEnv, runInterp)
import Parser (parseExpr, parseProgram)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, isEOF, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT)
import Text.Megaparsec (errorBundlePretty)
import Prelude hiding (span)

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
      interpret config fname content env
    _ -> usage >> exitFailure

-- Helper that parses the given source code to a program and tries to execute it,
-- unless the full code parses to an expression, in which case that expression is
-- evaluated and its result is printed.
-- Any changes to global variables are stored in the given environment.
interpret :: Config -> String -> String -> Env -> IO ()
interpret config fname code env = do
  -- first, try to parse the code as an expression and evaluate and print it if successful
  case parseExpr config fname code of
    Right expr -> runInterp env (eval expr) >>= either handleExc print
    -- if not, parse it as a program and carry on from there
    Left _ -> do
      program <- case parseProgram config fname code of
        Left err -> putStrLn (errorBundlePretty err) >> exitFailure
        Right p -> return p
      runInterp env (runProgram program) >>= either handleExc return
  where
    -- helpers that pretty-print an error and exit
    handleExc exc = case exc of
      Err err -> handleErr err
      EBreak spn -> mkErr spn "break"
      EContinue spn -> mkErr spn "continue"
      EReturn spn _ -> mkErr spn "return"
    handleErr err = putStrLn (ppError err code) >> exitFailure
    mkErr spn typ = handleErr $ runtimeError spn $ typ ++ " reached program's top-level"


-- Starts a REPL, i.e. interactive evaluation loop
repl :: Config -> Env -> IO ()
repl config env = do
  _ <- installHandler sigINT (Catch $ putStrLn "" >> repl config env) Nothing
  repl'
  where
    repl' = do
      putStr ">> "
      hFlush stdout
      done <- isEOF
      if done
        then putStrLn ""
        else do
          code <- getLine
          if null code || code == "exit"
            then return ()
            else do
              interpret config "<stdin>" code env
              repl'

usage :: IO ()
usage = putStrLn "usage: hlox <filename>"
