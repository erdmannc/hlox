{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

module Interpreter.Expr (eval) where

-- This module contains the part of the interpreter responsible for evaluating expressions
-- to values.

import AST
  ( BinOpKind (..),
    Expr,
    ExprKind (..),
    Literal (..),
    UnOpKind (..),
  )
import Control.Monad.State (StateT, get)
import Control.Monad.Trans (lift)
import Error (Error, nameError, typeError)
import Interpreter.Value (Frame (..), Lookup (..), Value (..), typ)
import Parser.Pos (Span, Spanned (..))
import Prelude hiding (lookup, span)

-- An evaluation, givne a frame, is a stateful computation of either an error or a value.
-- Note that evluating expressions is stateful due to functions with side-effects.
type Eval f = StateT f (Either Error) Value

-- Helper that wraps an error into an Eval
err :: Error -> Eval f
err = lift . Left

eval :: (Frame f, Variable f ~ String) => Expr -> Eval f
eval expr = eval' (span expr) (val expr)

eval' :: (Frame f, Variable f ~ String) => Span -> ExprKind -> Eval f
eval' _ (Literal l) = lift $ evalLit l
eval' spn (Var v) = do
  state <- get
  case lookup state v of
    Defined x -> lift $ Right x
    Declared ->
      err $
        nameError spn $
          "attempting to use declared, but uninitialized variable '" ++ v ++ "'"
    Missing -> err $ nameError spn $ "attempting to use undeclared variable '" ++ v ++ "'"
eval' _ (Grouping e) = eval e
eval' spn (Unary op e) = eval e >>= lift . evalUn spn (val op)
eval' spn (Binary op l r) = do
  lv <- eval l
  rv <- eval r
  lift $ evalBin spn (val op) lv rv
eval' _ (Ternary cond l r) = do
  cv <- eval cond
  case cv of
    Bool True -> eval l
    Bool False -> eval r
    _ -> err $ typeError (span cond) $ "condition must have type bool, but was " ++ show cv

-- Helper that applies a unary operator to two values.
evalUn :: Span -> UnOpKind -> Value -> Either Error Value
evalUn s op v = case (op, v) of
  (Neg, Int x) -> Right $ Int $ -x
  (Neg, Float x) -> Right $ Float $ -x
  (Not, Bool b) -> Right $ Bool $ not b
  _ -> Left $ typeError s $ "invalid operator " ++ show op ++ " for type " ++ typ v

-- Helper that applies a binary operator to two values.
evalBin :: Span -> BinOpKind -> Value -> Value -> Either Error Value
evalBin s op l r = case (op, l, r) of
  (Add, Int x, Int y) -> Right $ Int $ x + y
  (Sub, Int x, Int y) -> Right $ Int $ x - y
  (Mul, Int x, Int y) -> Right $ Int $ x * y
  (Div, Int x, Int y) -> Right $ Int $ x `div` y
  (Mod, Int x, Int y) -> Right $ Int $ x `mod` y
  (Pow, Int x, Int y) -> Right $ Int $ x ^ y
  (Add, Float x, Float y) -> Right $ Float $ x + y
  (Sub, Float x, Float y) -> Right $ Float $ x - y
  (Mul, Float x, Float y) -> Right $ Float $ x * y
  (Div, Float x, Float y) -> Right $ Float $ x / y
  (Pow, Float x, Float y) -> Right $ Float $ x ** y
  (Equal, Int x, Int y) -> Right $ Bool $ x == y
  (Equal, Float x, Float y) -> Right $ Bool $ x == y
  (Equal, Bool x, Bool y) -> Right $ Bool $ x == y
  (Equal, Str x, Str y) -> Right $ Bool $ x == y
  (Equal, Nil, Nil) -> Right $ Bool True
  (Equal, Nil, _) -> Right $ Bool False
  (Equal, _, Nil) -> Right $ Bool False
  (Nequal, _, _) -> negateVal $ evalBin s Equal l r
  (Less, Int x, Int y) -> Right $ Bool $ x < y
  (Less, Float x, Float y) -> Right $ Bool $ x < y
  (Lequal, Int x, Int y) -> Right $ Bool $ x <= y
  (Lequal, Float x, Float y) -> Right $ Bool $ x <= y
  (Greater, _, _) -> negateVal $ evalBin s Lequal l r
  (Gequal, _, _) -> negateVal $ evalBin s Less l r
  (Land, Bool x, Bool y) -> Right $ Bool $ x && y
  (Lor, Bool x, Bool y) -> Right $ Bool $ x || y
  _ ->
    Left $
      typeError s $
        "invalid operator " ++ show op ++ " for types " ++ typ l ++ " and " ++ typ r

-- Helper that negates the result of an expression, which is known to evaluate to a bool
-- if it succeeds
{-# INLINE negateVal #-}
negateVal :: Either Error Value -> Either Error Value
negateVal v = case v of
  Right (Bool b) -> Right $ Bool $ not b
  e@(Left _) -> e
  _ -> error "unreachable"

{-# INLINE evalLit #-}
evalLit :: Literal -> Either Error Value
evalLit lit = Right $ case lit of
  LFloat f -> Float f
  LInt i -> Int i
  LStr s -> Str s
  LTrue -> Bool True
  LFalse -> Bool False
  LNil -> Nil
