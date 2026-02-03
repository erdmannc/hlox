module AST
  ( Pos,
    Span (..),
    withSpan,
    Spanned (..),
    start,
    end,
    UnOpKind (..),
    UnOp,
    BinOpKind (..),
    BinOp,
    Literal (..),
    ExprKind (..),
    Expr,
    Parser,
  )
where

-- This module defines the various items of Lox's abstract syntax tree (AST).
-- Each AST item is defined using two types: an enum representing the actual item itself,
-- represented by the "Kind" suffix, and a version augmenting the item with positional
-- information (i.e. its span).

import Config (Parser)
import Text.Megaparsec (getSourcePos)
import Text.Megaparsec.Pos (SourcePos)
import Prelude hiding (span)

-- Helper datatypes and accessor functions for AST items' positional information.
type Pos = SourcePos

data Span = Span {spanStart :: Pos, spanEnd :: Pos}
  deriving (Show)

data Spanned a = Spanned {val :: a, span :: Span}

start, end :: Spanned a -> Pos
start = spanStart . span
end = spanEnd . span

-- if AST items can be compared, their spanned versions are compared by only
-- comparing the underlying items, ignoring their spans.
-- This is useful e.g. to compare operators.
instance (Eq a) => Eq (Spanned a) where
  Spanned {val = x} == Spanned {val = y} = x == y

-- support pretty-printing of spanned AST items whenever the item can be printed
instance (Show a) => Show (Spanned a) where
  show (Spanned {val = v, span = s}) = show v ++ " at " ++ pos
    where
      pos = show (spanStart s) ++ " -- " ++ show (spanEnd s)

-- parser combinator that parses a spanned version of a parsed item
withSpan :: Parser a -> Parser (Spanned a)
withSpan p = do
  from <- getSourcePos
  x <- p
  to <- getSourcePos
  let s = Span {spanStart = from, spanEnd = to}
  return Spanned {val = x, span = s}

-- Unary Operators
data UnOpKind = Not | Neg
  deriving (Eq, Show)

type UnOp = Spanned UnOpKind

-- Binary Operators
data BinOpKind
  = Add
  | Sub
  | Mul
  | Div
  | Mod
  | Pow
  | Equal
  | Nequal
  | Less
  | Lequal
  | Greater
  | Gequal
  | Land
  | Lor
  deriving (Eq, Show)

type BinOp = Spanned BinOpKind

-- Literal Values
data Literal = LFloat Float | LInt Int | LStr String | LTrue | LFalse | LNil
  deriving (Show)

-- Expressions
data ExprKind
  = Literal Literal
  | Var String
  | Grouping Expr
  | Unary UnOp Expr
  | Binary BinOp Expr Expr
  | Ternary Expr Expr Expr
  deriving (Show)

-- NOTE: these are not yet supported
-- \| Tuple [Expr]
-- \| Call Expr [Expr] (M.Map String Expr)
-- \| Lambda [Argument] Stmt

type Expr = Spanned ExprKind
