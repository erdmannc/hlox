module Interpreter.Value
  ( Value (..),
    display,
    typ,
    Interp,
    runInterp,
    ExcFlow (..),
    throwErr,
    Env,
    Cell,
    emptyEnv,
    newCell,
    bind,
    bindGlobal,
    enterBlock,
    checkLocal,
    checkGlobal,
    findCell,
    readCell,
    writeCell,
  )
where

-- This module defines the values that expressions and variables can have at runtime
-- within the interpreter, the environment storing the variables, and the monad that the
-- interpreter runs in.

import AST (Argument, Stmt)
import Config (Config (..))
import Control.Applicative ((<|>))
import Control.Monad (when)
import Control.Monad.Except (ExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, asks, runReaderT)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as M
import qualified Data.Set as S
import Error (Error, nameError)
import Pos (Span)

-- The different values an expression or variable might have at runtime.
-- A closure consists of a function's arguments and body as well as the environment the
-- function was defined in.
-- The fields are strict, since repeatedly updating a variable without inspecting it would
-- otherwise build up a long chain of unevaluated computations.
data Value
  = Int !Int
  | Float !Double
  | Str !String
  | Bool !Bool
  | Nil
  | Closure ![Argument] !Stmt !Env

instance Show Value where
  show (Int i) = show i
  show (Float f) = show f
  show (Str str) = show str
  show (Bool True) = "true"
  show (Bool False) = "false"
  show Nil = "nil"
  show (Closure {}) = "<function>"

-- The representation of a value in a program's output. In contrast to show, which represents
-- a value as it is written in the source code, this does not quote or escape strings.
display :: Value -> String
display (Str str) = str
display v = show v

typ :: Value -> String
typ (Int _) = "int"
typ (Float _) = "float"
typ (Str _) = "str"
typ (Bool _) = "bool"
typ Nil = "nil"
typ (Closure {}) = "function"

-- A cell is the mutable storage of a single variable. It is empty as long as the variable
-- is declared, but not yet initialized.
type Cell = IORef (Maybe Value)

-- A scope determines which variables are visible and which cells they refer to
type Scope = M.Map String Cell

-- An environment consists of all variables that are currently visible.
-- The local variables are immutable (although the contents of their cells are not), so that
-- a closure sees exactly those variables that existed when it was defined.
-- In contrast, the global variables are mutable, since functions may refer to globals that
-- are only declared later.
-- Additionally, we keep track of the variables declared in the current block (as opposed to
-- an enclosing one) to distinguish redeclaring a variable from shadowing it.
data Env = Env
  { envConfig :: Config,
    globals :: IORef Scope,
    locals :: Scope,
    blockVars :: S.Set String
  }

-- Representation of exceptional control flow, i.e. either an error that will abort
-- the program or a change in control flow due to return, break, or continue.
data ExcFlow = Err Error | EReturn Span Value | EBreak Span | EContinue Span

-- The monad that the interpreter runs in: a computation that can access the current
-- environment, be aborted by exceptional control flow, and perform IO.
type Interp = ReaderT Env (ExceptT ExcFlow IO)

runInterp :: Env -> Interp a -> IO (Either ExcFlow a)
runInterp env comp = runExceptT $ runReaderT comp env

-- Helper that aborts the current computation with an error
throwErr :: Error -> Interp a
throwErr = throwError . Err

-- Creates an environment without any variables
emptyEnv :: Config -> IO Env
emptyEnv config = do
  globs <- newIORef M.empty
  return Env {envConfig = config, globals = globs, locals = M.empty, blockVars = S.empty}

-- Creates a new cell with the given contents (if any)
newCell :: Maybe Value -> Interp Cell
newCell = liftIO . newIORef

-- Extends an environment by a local variable referring to the given cell, shadowing any
-- existing variable with the same name. This is meant to be used together with 'local'.
bind :: String -> Cell -> Env -> Env
bind v cell env =
  env {locals = M.insert v cell (locals env), blockVars = S.insert v (blockVars env)}

-- Marks the start of a new block, in which no variables have been declared yet.
-- This is meant to be used together with 'local'.
enterBlock :: Env -> Env
enterBlock env = env {blockVars = S.empty}

-- Adds a global variable referring to the given cell
bindGlobal :: String -> Cell -> Interp ()
bindGlobal v cell = do
  env <- ask
  liftIO $ modifyIORef' (globals env) (M.insert v cell)

-- Fails if declaring the given local / global variable would be a forbidden redeclaration
checkLocal, checkGlobal :: Span -> String -> Interp ()
checkLocal spn v = do
  env <- ask
  checkRedeclaration spn v $ v `S.member` blockVars env
checkGlobal spn v = do
  env <- ask
  globs <- liftIO $ readIORef (globals env)
  checkRedeclaration spn v $ v `M.member` globs

-- Helper that fails if a variable already exists, unless redeclarations are allowed
checkRedeclaration :: Span -> String -> Bool -> Interp ()
checkRedeclaration spn v exists = do
  allowed <- asks (allowRedeclaration . envConfig)
  when (exists && not allowed) $
    throwErr $
      nameError spn $
        "attempting to redeclare variable '" ++ v ++ "'"

-- Finds the cell that a variable currently refers to (if it exists)
findCell :: String -> Interp (Maybe Cell)
findCell v = do
  env <- ask
  globs <- liftIO $ readIORef (globals env)
  return $ M.lookup v (locals env) <|> M.lookup v globs

readCell :: Cell -> Interp (Maybe Value)
readCell = liftIO . readIORef

writeCell :: Cell -> Value -> Interp ()
writeCell cell = liftIO . writeIORef cell . Just
