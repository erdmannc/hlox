module AST
  ( UnOpKind (..),
    UnOp,
    BinOpKind (..),
    BinOp,
    Literal (..),
    ExprKind (..),
    Expr,
    StmtKind(..),
    Stmt,
    Program,
    Method,
    Argument,
  )
where

-- This module defines the various items of Lox's abstract syntax tree (AST).
-- Each AST item is defined using two types: an enum representing the actual item itself,
-- represented by the "Kind" suffix, and a version augmenting the item with positional
-- information (i.e. its span).

import Pos (Spanned)
import Prelude hiding (span)

-- Unary Operators
data UnOpKind = Not | Neg
  deriving (Eq)

type UnOp = Spanned UnOpKind

instance Show UnOpKind where
  show Not = "!"
  show Neg = "-"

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
  deriving (Eq)

type BinOp = Spanned BinOpKind

instance Show BinOpKind where
  show op = case op of
    Add -> "+"
    Sub -> "-"
    Mul -> "*"
    Div -> "/"
    Mod -> "%"
    Pow -> "^"
    Equal -> "=="
    Nequal -> "!="
    Less -> "<"
    Lequal -> "<="
    Greater -> ">"
    Gequal -> ">="
    Land -> "&&"
    Lor -> "||"

-- Literal Values
data Literal = LFloat Double |LInt Int | LStr String | LTrue | LFalse | LNil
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

-- Statements
data StmtKind
  = ExprStmt Expr
  | VarDecl String (Maybe Expr)
  | Assign String Expr
  | Block [Stmt]
  | If Expr Stmt (Maybe Stmt)
  | -- the optional statement is a for-loop's update, which is run after each iteration
    While Expr Stmt (Maybe Stmt)
  | Break
  | Continue
  | Return Expr
  | Function String [Argument] Stmt
  | Class String [Method]
  -- NOTE: this is a temporary statement to print expressions until we have a working stdlib
  | Print Expr
  deriving (Show)

type Stmt = Spanned StmtKind

-- A program is a list of declarations, which are themselves represented as statements
type Program = [Stmt]

type Method = ()

type Argument = ()
