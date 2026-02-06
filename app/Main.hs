module Main where

import Config (defaultConfig)
import Control.Monad.State (runStateT)
import Error (ppError)
import Interpreter.Expr (eval)
import Interpreter.Value (Env, empty)
import Parser.Expr (pExpr)
import Parser.Lexer (pSpace)
import Parser.Pos (SourcePos (..), sourceColumn, sourceLine, sourceName)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Megaparsec (eof, errorBundlePretty, pos1, runParser, (<?>))
import Prelude hiding (span)

usage :: IO ()
usage = putStrLn "usage: hlox <filename>"

main :: IO ()
main = do
  args <- getArgs
  fname <- case args of
    [n] -> return n
    _ -> usage >> exitFailure
  content <- readFile fname
  -- TODO: parse from commandline args
  let config = defaultConfig
  let parser = pSpace *> pExpr <* (eof <?> "EOF")
  let dummyPos = SourcePos {sourceName = fname, sourceLine = pos1, sourceColumn = pos1}
  let parserT = runStateT parser (config, dummyPos)
  let ast = runParser parserT fname content
  expr <- case ast of
    Left err -> putStrLn (errorBundlePretty err) >> exitFailure
    Right (e, _) -> return e
  let res = eval (empty :: Env) expr
  case res of
    Left err -> putStrLn $ ppError err content
    Right v -> putStrLn $ "=> " ++ show v
