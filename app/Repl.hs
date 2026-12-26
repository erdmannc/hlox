{-# LANGUAGE RankNTypes #-}

module Repl (repl) where

-- This module defines the REPL, i.e. interactive evaluation loop.
-- Reading input is done by haskeline, which provides line editing and a history of previous
-- inputs (using arrow up / down).

import Config (Config)
import Control.Exception (ErrorCall, catch)
import Control.Monad (when)
import Control.Monad.Catch (mask)
import Control.Monad.IO.Class (liftIO)
import Interpreter (interpret)
import Interpreter.Value (Env)
import System.Console.Haskeline
  ( InputT,
    Settings (..),
    getInputLine,
    handleInterrupt,
    noCompletion,
    outputStrLn,
    runInputT,
    withInterrupt,
  )

-- The history is only kept in memory, i.e. it is not saved to a file
settings :: Settings IO
settings =
  Settings {complete = noCompletion, historyFile = Nothing, autoAddHistory = True}

-- Starts a REPL.
-- Both errors and Ctrl-C only abort the current input. Any side-effects that happened before
-- that are kept.
repl :: Config -> Env -> IO ()
repl config env =
  -- interrupts are only let through while processing an input, where they are caught.
  -- otherwise, one arriving between two inputs would terminate the REPL
  runInputT settings $ withInterrupt $ mask loop
  where
    loop :: (forall a. InputT IO a -> InputT IO a) -> InputT IO ()
    loop restore = do
      continue <- handleInterrupt (outputStrLn "" >> return True) (restore step)
      when continue $ loop restore

    -- processes a single input, returning whether to continue afterwards
    step :: InputT IO Bool
    step = do
      input <- getInputLine ">> "
      case input of
        -- there is no more input, e.g. due to Ctrl-D
        Nothing -> return False
        Just "exit" -> return False
        -- NOTE: an empty line is just an empty program, so it does nothing
        Just code -> do
          res <- liftIO $ interpret config "<stdin>" code env `catch` onInternal
          either outputStrLn return res
          return True

    -- failures of the interpreter itself, e.g. due to features that aren't implemented yet
    onInternal :: ErrorCall -> IO (Either String ())
    onInternal e = return $ Left $ "InternalError: " ++ show e
