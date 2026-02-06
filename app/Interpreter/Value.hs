{-# LANGUAGE TypeFamilies #-}

module Interpreter.Value
  ( Value (..),
    Env,
    Lookup (..),
    ProgState,
    VarState (..),
    typ,
    push,
    pop,
  )
where

-- This module defines the values that expressions and variables can have at runtime
-- within the interpreter.

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty, singleton, uncons, (<|))
import qualified Data.Map as M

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

-- An environment/frame is given by a map from variables to values.
-- Variables that are defined have an actual value, whereas variables that are declared,
-- but not yet defined have no value (even though they do exist in the map).
newtype Env = Env (M.Map String (Maybe Value))

data Lookup = Defined Value | Declared | Missing

-- A program's state is then just the list of frames active in the current scope.
type ProgState = NonEmpty Env

-- Both program states and environments allow looking up, declaring, and defining variables,
-- which we move into a dataclass.
class VarState a where
  type Variable a :: Type
  empty :: a
  declare :: a -> Variable a -> a
  set :: a -> Variable a -> Value -> a
  get :: a -> Variable a -> Lookup

-- An Env is the simplest example of a VarState consisting of just a single map.
instance VarState Env where
  type Variable Env = String
  empty = Env M.empty
  declare (Env m) v = Env $ M.insert v Nothing m
  set (Env m) v x = Env $ M.insert v (Just x) m
  get (Env m) v = case v `M.lookup` m of
    Just (Just x) -> Defined x
    Just Nothing -> Declared
    Nothing -> Missing

-- ProgState now works by declaring/setting variables in the topmost frame
-- and looking up variables in one frame after the other until it is found
-- or no frames are left.
instance (VarState e) => VarState (NonEmpty e) where
  type Variable (NonEmpty e) = Variable e
  empty = singleton empty
  declare (e :| es) v = declare e v :| es
  set (e :| es) v x = set e v x :| es
  get (e :| es) v = case get e v of
    Missing -> case nonEmpty es of
      Nothing -> Missing
      Just es' -> get es' v
    x -> x

push, pop :: ProgState -> ProgState
push s = empty <| s
pop s = case uncons s of
  (_, Just s') -> s'
  (_, Nothing) -> error "attempting to pop ProgState with single frame"
