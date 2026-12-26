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
import Error (Error, nameError, runtimeError, typeError)
import Interpreter.Value (Interp, Value (..), findCell, readCell, throwErr, typ)
import Pos (Span, Spanned (..))
import Prelude hiding (span)

-- Helper that lifts the result of a pure evaluation into the interpreter
liftEval :: Either Error a -> Interp a
liftEval = either throwErr return

-- Note that evaluating expressions uses the same monad as executing statements, since
-- expressions can have side-effects due to function calls.
eval :: Expr -> Interp Value
eval expr = eval' (span expr) (val expr)

eval' :: Span -> ExprKind -> Interp Value
eval' _ (Literal l) = liftEval $ evalLit l
eval' spn (Var v) = do
  cell <- findCell v
  case cell of
    Nothing ->
      throwErr $ nameError spn $ "attempting to use undeclared variable '" ++ v ++ "'"
    Just c -> readCell c >>= maybe uninitialized return
  where
    uninitialized =
      throwErr $
        nameError spn $
          "attempting to use declared, but uninitialized variable '" ++ v ++ "'"
eval' _ (Grouping e) = eval e
eval' spn (Unary op e) = eval e >>= liftEval . evalUn spn (val op)
eval' spn (Binary op l r) = do
  lv <- eval l
  case (val op, lv) of
    -- logical operators only evaluate their right operand if it affects the result
    (Land, Bool False) -> return lv
    (Lor, Bool True) -> return lv
    _ -> eval r >>= liftEval . evalBin spn (val op) lv
eval' _ (Ternary cond l r) = do
  cv <- eval cond
  case cv of
    Bool True -> eval l
    Bool False -> eval r
    _ -> throwErr $ typeError (span cond) $ "condition must have type bool, but was " ++ show cv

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
  -- if only one operand is a float, convert the other one (if the operator supports floats)
  (_, Int x, Float _) | supportsFloat -> evalBin s op (Float $ fromIntegral x) r
  (_, Float _, Int y) | supportsFloat -> evalBin s op l (Float $ fromIntegral y)
  (Add, Int x, Int y) -> Right $ Int $ x + y
  (Sub, Int x, Int y) -> Right $ Int $ x - y
  (Mul, Int x, Int y) -> Right $ Int $ x * y
  (Div, Int _, Int 0) -> Left $ runtimeError s "division by zero"
  -- dividing the smallest integer by -1 overflows, which div does not wrap, but fails on
  (Div, Int x, Int (-1)) -> Right $ Int $ -x
  (Div, Int x, Int y) -> Right $ Int $ x `div` y
  (Mod, Int _, Int 0) -> Left $ runtimeError s "modulo by zero"
  (Mod, Int x, Int y) -> Right $ Int $ x `mod` y
  (Pow, Int x, Int y)
    | y < 0 -> Left $ runtimeError s "negative exponent for integer power"
    | otherwise -> Right $ Int $ x ^ y
  (Add, Float x, Float y) -> Right $ Float $ x + y
  (Sub, Float x, Float y) -> Right $ Float $ x - y
  (Mul, Float x, Float y) -> Right $ Float $ x * y
  (Div, Float x, Float y) -> Right $ Float $ x / y
  (Pow, Float x, Float y) -> Right $ Float $ x ** y
  (Add, Str x, Str y) -> Right $ Str $ x ++ y
  (Equal, Int x, Int y) -> Right $ Bool $ x == y
  (Equal, Float x, Float y) -> Right $ Bool $ x == y
  (Equal, Bool x, Bool y) -> Right $ Bool $ x == y
  (Equal, Str x, Str y) -> Right $ Bool $ x == y
  (Equal, Nil, Nil) -> Right $ Bool True
  -- TODO: functions need an identity in order to be comparable
  (Equal, Closure {}, Closure {}) -> invalid
  -- values of different types are never equal
  (Equal, _, _) -> Right $ Bool False
  (Nequal, _, _) -> case evalBin s Equal l r of
    Right (Bool b) -> Right $ Bool $ not b
    _ -> invalid
  (Less, Int x, Int y) -> Right $ Bool $ x < y
  (Less, Float x, Float y) -> Right $ Bool $ x < y
  (Lequal, Int x, Int y) -> Right $ Bool $ x <= y
  (Lequal, Float x, Float y) -> Right $ Bool $ x <= y
  (Greater, Int x, Int y) -> Right $ Bool $ x > y
  (Greater, Float x, Float y) -> Right $ Bool $ x > y
  (Gequal, Int x, Int y) -> Right $ Bool $ x >= y
  (Gequal, Float x, Float y) -> Right $ Bool $ x >= y
  (Land, Bool x, Bool y) -> Right $ Bool $ x && y
  (Lor, Bool x, Bool y) -> Right $ Bool $ x || y
  _ -> invalid
  where
    supportsFloat = op `notElem` [Mod, Land, Lor]
    invalid =
      Left $
        typeError s $
          "invalid operator " ++ show op ++ " for types " ++ typ l ++ " and " ++ typ r

{-# INLINE evalLit #-}
evalLit :: Literal -> Either Error Value
evalLit lit = Right $ case lit of
  LFloat f -> Float f
  LInt i -> Int i
  LStr s -> Str s
  LTrue -> Bool True
  LFalse -> Bool False
  LNil -> Nil
