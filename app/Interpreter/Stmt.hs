module Interpreter.Stmt (runProgram) where

-- This module defines the main part of the interpreter, which is responsible
-- for executing statements.

import AST (Program, Stmt, StmtKind (..))
import Control.Monad (forM_, void, when)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (local)
import Error (nameError, typeError)
import Interpreter.Expr (eval)
import Interpreter.Value
  ( ExcFlow (..),
    Interp,
    Value (..),
    bind,
    bindGlobal,
    checkGlobal,
    checkLocal,
    enterBlock,
    findCell,
    newCell,
    throwErr,
    writeCell,
  )
import Parser.Pos (Span, Spanned (..))
import Prelude hiding (span)

-- A program executes its declarations sequentially
runProgram :: Program -> Interp ()
runProgram = mapM_ run

run :: Stmt -> Interp ()
run s = run' (span s) (val s)

run' :: Span -> StmtKind -> Interp ()
-- an expression statement just evaluates the expression and discards the result
run' _ (ExprStmt e) = void $ eval e
-- a variable declaration creates a new cell containing the evaluated initializer (if any).
-- NOTE: declarations within a block are handled by runBlock, so this one must be global
run' spn (VarDecl v initial) = do
  checkGlobal spn v
  traverse eval initial >>= newCell >>= bindGlobal v
-- an assignment updates the cell of an existing variable to the evaluated rhs
run' spn (Assign v e) = do
  ev <- eval e
  cell <- findCell v
  case cell of
    Just c -> writeCell c ev
    Nothing ->
      throwErr $ nameError spn $ "attempting to assign to undeclared variable '" ++ v ++ "'"
run' _ (Block stmts) = runBlock stmts
-- an if statement evaluates the condition, then executing the appropriate arm
run' _ (If cond thn els) = do
  cv <- eval cond
  cb <- case cv of
    Bool b -> return b
    _ -> throwErr $ typeError (span cond) "if-condition must evaluate to bool"
  let arm = if cb then Just thn else els
  forM_ arm run
-- a while loop runs its body as long as the condition evaluates to true
run' _ (While cond body desugared) = loop `catchError` onBreak
  where
    loop = do
      cv <- eval cond
      cb <- case cv of
        Bool b -> return b
        _ -> throwErr $ typeError (span cond) "loop-condition must evaluate to bool"
      when cb $ (run body `catchError` onContinue) >> loop

    -- a break ends the whole loop, whereas a continue only ends the current iteration,
    -- potentially running an update-statement first.
    -- in all other cases (i.e. an error or return), simply propagate that upwards
    onBreak, onContinue :: ExcFlow -> Interp ()
    onBreak (EBreak _) = return ()
    onBreak exc = throwError exc
    onContinue (EContinue _) = runUpdate
    onContinue exc = throwError exc

    -- helper that runs the loop's update statement (if there is one)
    runUpdate
      | not desugared = return ()
      | otherwise = case val body of
          Block [_, update] -> run update
          _ -> error "invalid body representation of desugard for-loop"
-- break and continue statements simply abort with the appropriate control flow
run' spn Break = throwError $ EBreak spn
run' spn Continue = throwError $ EContinue spn
run' _ _ = undefined

-- A block executes its statements sequentially. A variable declared in it is only visible to
-- the statements following its declaration, so these run in an extended environment.
-- The previous environment is automatically restored after the block.
runBlock :: [Stmt] -> Interp ()
runBlock = local enterBlock . runStmts
  where
    runStmts [] = return ()
    runStmts (s : rest) = case val s of
      VarDecl v initial -> do
        checkLocal (span s) v
        cell <- traverse eval initial >>= newCell
        local (bind v cell) (runStmts rest)
      _ -> run s >> runStmts rest
