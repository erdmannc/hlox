module Interpreter (interpret) where

-- This module is the entry point to interpreting source code, i.e. parsing and running it.

import AST.Pretty (ppExpr, ppProgram)
import Config (Config (..), Stage (..))
import Control.Monad (when)
import Data.Bifunctor (first)
import Error (ppError, runtimeError)
import Interpreter.Expr (eval)
import Interpreter.Stmt (runProgram)
import Interpreter.Value (Env, ExcFlow (..), runInterp)
import Parser (parseExpr, parseProgram)
import Text.Megaparsec (errorBundlePretty)

-- Parses the given source code to a program and tries to execute it,
-- unless the full code parses to an expression, in which case that expression is
-- evaluated and its result is printed.
-- Any changes to global variables are stored in the given environment.
-- If anything fails, the pretty-printed error is returned, so that the caller can decide how
-- to proceed.
-- The configuration determines whether to print the AST and which stages to execute.
interpret :: Config -> String -> String -> Env -> IO (Either String ())
interpret config fname code env =
  -- first, try to parse the code as an expression and evaluate and print it if successful
  case parseExpr config fname code of
    Right expr -> afterParsing (ppExpr expr) $ do
      res <- runInterp env (eval expr)
      either (return . Left . ppExc) (fmap Right . print) res
    -- if not, parse it as a program and carry on from there
    Left _ -> case parseProgram config fname code of
      Left err -> return $ Left $ errorBundlePretty err
      Right program ->
        afterParsing (ppProgram program) $
          first ppExc <$> runInterp env (runProgram program)
  where
    -- helper that prints the given AST and runs the execution stage, each only if configured
    afterParsing ast execute = do
      when (printAST config) $ putStr ast
      if lastStage config >= Execution then execute else return $ Right ()

    -- helpers that pretty-print an error
    ppExc exc = case exc of
      Err err -> ppError err code
      EBreak spn -> topLevel spn "break"
      EContinue spn -> topLevel spn "continue"
      EReturn spn _ -> topLevel spn "return"
    topLevel spn typ =
      ppError (runtimeError spn $ typ ++ " reached program's top-level") code
