module Main where

import Config (defaultConfig)
import Control.Monad.Reader (runReaderT)
import Parser.Lexer (identifier)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import Text.Megaparsec (runParser, errorBundlePretty)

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
  let parser = runReaderT identifier config
  let res = runParser parser fname content
  case res of
    Left err -> putStrLn $ errorBundlePretty err
    Right name -> putStrLn $ "parsed identifier '" ++ name ++ "'"
  putStrLn "done"
