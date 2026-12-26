module AST.Pretty (ppProgram, ppExpr) where

-- This module defines how to pretty-print an AST as a tree, where each item is printed on
-- its own line with its children indented underneath it, e.g. for "var a = 1 + 2 * b;":
--
--   VarDecl a
--   |- Add
--      |- 1
--      |- Mul
--         |- 2
--         |- Var b

import AST
import Data.Tree (Tree (..))
import Pos (Spanned (..))

-- Pretty-prints all of a program's declarations below each other
ppProgram :: Program -> String
ppProgram = concatMap (render . stmtTree)

ppExpr :: Expr -> String
ppExpr = render . exprTree

-- Renders a tree with one line per node
render :: Tree String -> String
render = unlines . draw
  where
    draw (Node label children) = label : drawChildren children

    drawChildren [] = []
    drawChildren [c] = attach "   " c
    -- if there are further children, the line must continue next to this child's subtree
    drawChildren (c : cs) = attach "|  " c ++ drawChildren cs

    -- connects a child to its parent, using the given indentation for the child's subtree
    attach indent child = zipWith (++) ("|- " : repeat indent) (draw child)

-- Adds a prefix to a tree's root that describes its role within its parent.
-- This is used if the role is not obvious, e.g. since some children are optional.
as :: String -> Tree String -> Tree String
as role (Node label children) = Node (role ++ ": " ++ label) children

leaf :: String -> Tree String
leaf label = Node label []

exprTree :: Expr -> Tree String
exprTree e = case val e of
  Literal l -> leaf $ ppLiteral l
  Var v -> leaf $ "Var " ++ v
  Grouping inner -> Node "Grouping" [exprTree inner]
  Unary op x -> Node (unOpName $ val op) [exprTree x]
  Binary op l r -> Node (binOpName $ val op) [exprTree l, exprTree r]
  Ternary cond l r ->
    Node "Ternary" ["cond" `as` exprTree cond, "then" `as` exprTree l, "else" `as` exprTree r]

stmtTree :: Stmt -> Tree String
stmtTree s = case val s of
  ExprStmt e -> Node "ExprStmt" [exprTree e]
  VarDecl v initial -> Node ("VarDecl " ++ v) $ optional exprTree initial
  Assign v e -> Node ("Assign " ++ v) [exprTree e]
  Block stmts -> Node "Block" $ map stmtTree stmts
  If cond thn els ->
    Node "If" $
      ["cond" `as` exprTree cond, "then" `as` stmtTree thn]
        ++ optional (as "else" . stmtTree) els
  While cond body update ->
    Node "While" $
      ["cond" `as` exprTree cond, "body" `as` stmtTree body]
        ++ optional (as "update" . stmtTree) update
  Break -> leaf "Break"
  Continue -> leaf "Continue"
  Return e -> Node "Return" [exprTree e]
  -- TODO: print arguments and methods once they are represented in the AST
  Function f _ body -> Node ("Function " ++ f) [stmtTree body]
  Class c _ -> leaf $ "Class " ++ c
  Print e -> Node "Print" [exprTree e]
  where
    optional f = maybe [] (\x -> [f x])

ppLiteral :: Literal -> String
ppLiteral l = case l of
  LFloat f -> show f
  LInt i -> show i
  LStr s -> show s
  LTrue -> "true"
  LFalse -> "false"
  LNil -> "nil"

unOpName :: UnOpKind -> String
unOpName op = case op of
  Not -> "Not"
  Neg -> "Neg"

binOpName :: BinOpKind -> String
binOpName op = case op of
  Add -> "Add"
  Sub -> "Sub"
  Mul -> "Mul"
  Div -> "Div"
  Mod -> "Mod"
  Pow -> "Pow"
  Equal -> "Equal"
  Nequal -> "Nequal"
  Less -> "Less"
  Lequal -> "Lequal"
  Greater -> "Greater"
  Gequal -> "Gequal"
  Land -> "Land"
  Lor -> "Lor"
