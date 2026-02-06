{-# LANGUAGE TypeApplications #-}

module Main where

import Config (Config, defaultConfig)
import Control.Monad.State (runStateT)
import Error (ppError)
import Interpreter.Expr (eval)
import Interpreter.Value (Env, VarState (..), empty)
import Parser.Expr (pExpr)
import Parser.Lexer (pSpace)
import Parser.Pos (SourcePos (..), sourceColumn, sourceLine, sourceName)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, isEOF, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT)
import Text.Megaparsec (eof, errorBundlePretty, pos1, runParser, (<?>))
import Prelude hiding (span)

-- main function that either runs the file with the given name or starts a REPL
main :: IO ()
main = do
  args <- getArgs
  -- TODO: parse from commandline args
  let config = defaultConfig
  case args of
    [] -> repl config
    [fname] -> do
      content <- readFile fname
      evalExpr config fname content
    _ -> usage >> exitFailure

-- Helper that takes the given source code, parses it to an expression,
-- evaluates it, and prints the result.
evalExpr :: Config -> String -> String -> IO ()
evalExpr config fname code = do
  let parser = pSpace *> pExpr <* (eof <?> "EOF")
  let dummyPos = SourcePos {sourceName = fname, sourceLine = pos1, sourceColumn = pos1}
  let parserT = runStateT parser (config, dummyPos)
  let ast = runParser parserT fname code
  expr <- case ast of
    Left err -> putStrLn (errorBundlePretty err) >> exitFailure
    Right (e, _) -> return e
  let res = eval (empty @Env) expr
  case res of
    Left err -> putStrLn $ ppError err code
    Right v -> print v

-- Starts a REPL, i.e. interactive evaluation loop
repl :: Config -> IO ()
repl config = do
  _ <- installHandler sigINT (Catch $ putStrLn "" >> repl config) Nothing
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
              evalExpr config "<stdin>" code
              repl'

usage :: IO ()
usage = putStrLn "usage: hlox <filename>"
