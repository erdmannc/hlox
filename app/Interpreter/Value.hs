{-# LANGUAGE TypeFamilies #-}

module Interpreter.Value
  ( Value (..),
    Env,
    Lookup (..),
    ProgState,
    Frame (..),
    Frames (..),
    ExcFlow (..),
    typ,
  )
where

-- This module defines the values that expressions and variables can have at runtime
-- within the interpreter.

import Error (Error)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, singleton, uncons, (<|))
import qualified Data.Map as M
import Prelude hiding (lookup)

-- The different values an expression or variable might have at runtime
data Value = Int Int | Float Float | Str String | Bool Bool | Nil
  deriving (Eq)

instance Show Value where
  show (Int i) = show i
  show (Float f) = show f
  show (Str str) = show str
  show (Bool True) = "true"
  show (Bool False) = "false"
  show Nil = "nil"

typ :: Value -> String
typ (Int _) = "int"
typ (Float _) = "float"
typ (Str _) = "str"
typ (Bool _) = "bool"
typ Nil = "nil"

data Lookup = Defined Value | Declared | Missing

-- A frame allows looking up, declaring, and defining variables
class Frame f where
  type Variable f :: Type
  empty :: f
  declare :: f -> Variable f -> f
  set :: f -> Variable f -> Value -> f
  lookup :: f -> Variable f -> Lookup

-- To actually interpret a program, we need multiple frames, which support pushing
-- a new (empty) frame and popping the topmost frame
class Frame f => Frames f where
  push :: f -> f
  pop :: f -> f

-- A (nonempty) stack of frames can also be used as a frame, working on the topmost one
instance (Frame f) => Frame (NonEmpty f) where
  type Variable (NonEmpty f) = Variable f
  empty = singleton empty
  declare (f :| fs) v = declare f v :| fs
  -- TODO: this is wrong! first find the first frame where the variable exists!
  set stack@(frame :| frames) v x = case trySet stack of
    -- if some frame already contained the variable, the helper updated it
    Just stack' -> stack'
    -- otherwise, just set the variable in the topmost frame
    Nothing -> set frame v x :| frames
    where
      -- helper that tries to update the variable in the topmost frame where it exists
      -- (i.e. is defined or declared), returning the updated stack or Nothing
      trySet (f :| fs) = case lookup f v of
        -- if the topmost frame does not contain the variable, check the remaining frames
        Missing -> case nonEmpty fs of
          -- if there are no remaining frames, terminate
          Nothing -> Nothing
          -- otherwise recurse
          Just fs' -> case trySet fs' of
            Just fs'' -> Just $ f <| fs''
            Nothing -> Nothing
        -- if the topmost frame does contain the variable, update it in the topmost
        -- frame, returning the full updated stack
        _ -> Just $ set f v x :| fs

  lookup (f :| fs) v = case lookup f v of
    Missing -> case nonEmpty fs of
      Nothing -> Missing
      Just fs' -> lookup fs' v
    x -> x

-- A (nonempty) stack of frames is also the most straightforward program state
instance Frame f => Frames (NonEmpty f) where
  push fs = empty <| fs
  pop fs = case uncons fs of
    (_, Just fs') -> fs'
    (_, Nothing) -> error "attempting to pop empty stack of frames"

-- An environment is given by a map from variables to values.
-- Variables that are defined have an actual value, whereas variables that are declared,
-- but not yet defined have no value (even though they do exist in the map).
newtype Env = Env (M.Map String (Maybe Value))

-- A program's state is then just the list of frames active in the current scope.
type ProgState = NonEmpty Env

-- An Env is the simplest example of a frame consisting of just a single map.
instance Frame Env where
  type Variable Env = String
  empty = Env M.empty
  declare (Env m) v = Env $ M.insert v Nothing m
  set (Env m) v x = Env $ M.insert v (Just x) m
  lookup (Env m) v = case v `M.lookup` m of
    Just (Just x) -> Defined x
    Just Nothing -> Declared
    Nothing -> Missing

-- Representation of exceptional control flow, i.e. either an error that will abort
-- the program or a change in control flow due to return, break, or continue.
data ExcFlow f = Err Error | Return Value f | EBreak f | EContinue f
