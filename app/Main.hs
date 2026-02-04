module Main where

import Config (defaultConfig)
import Control.Monad.Reader (runReaderT)
import Parser.Lexer (pSpace)
import Parser.Expr (pExpr)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Megaparsec (runParser, errorBundlePretty, eof, (<?>))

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
  let parserT = runReaderT parser config
  let res = runParser parserT fname content
  case res of
    Left err -> putStrLn $ errorBundlePretty err
    Right name -> putStrLn $ "parsed expression:\n" ++ show name
  putStrLn "done"
