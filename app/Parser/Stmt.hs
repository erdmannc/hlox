module Parser.Stmt (pDeclaration) where

-- This module defines a parser for statement as well as all kinds of statements.
-- Function and class declarations are defined in Parser.Decl.
{-
  declaration   =>  classDecl
                   | funDecl
                   | varDecl
                   | statement
  statement      =>  exprOrAssign
                   | ifStmt
                   | whileStmt
                   | forStmt
                   | returnStmt
                   | block
                   | "break"
                   | "continue" ;
  exprOrAssign   =>  exprStmt
                   | assignment ;
  exprStmt       =>  expression ";" ;
  varDecl        =>  "var" IDENTIFIER ( "=" expression )? ";" ;
  assignOp       =>  "=" | "+=" | "-=" | "*=" | "/=" | "%=" | "^=" | "&&=" | "||="
  assignment     =>  IDENTIFIER assignOp expression ";" ;
  block          =>  "{" declaration* "}" ;
  ifStmt         =>  "if" "(" expression ")" statement ( "else" statement )? ;
  whileStmt      =>  "while" "(" expression ")" statement ;
  forStmt        =>  "for" "(" ( varDecl | exprOrAssign | ";" )
                     expression? ";" exprOrAssign? ")" statement ;
  returnStmt     =>  "return" expression? ";" ;
-}

-- Note: While technically permitted by the grammar, we disallow expression-statements
-- consisting of a single lambda. This is possible to parse, but does not do anything,
-- so it is simply disallowed.

import AST (BinOpKind (..), Expr, ExprKind (..), Literal (..), Stmt, StmtKind (..))
import Parser.Core (Parser, withSpan)
import Parser.Expr (pExpr)
import Parser.Lexer (pIdentifier, pKeyword, pOperator, pSymbol, parenthesized)
import Pos (Span, Spanned (..))
import Text.Megaparsec (choice, try, (<?>), (<|>))
import Prelude hiding (span)

-- TODO: add parser labels

-- Helper that parses a semicolon
pSemi :: Parser String
pSemi = pSymbol ";"

--  declaration    =>  classDecl
--                   | funDecl
--                   | varDecl
--                   | statement
pDeclaration :: Parser Stmt
pDeclaration = withSpan (choice [pVarDecl]) <|> pStmt <?> "statement or declaration"

--  statement      =>  exprOrAssign
--                   | ifStmt
--                   | whileStmt
--                   | forStmt
--                   | returnStmt
--                   | block
--                   | "break"
--                   | "continue" ;
pStmt :: Parser Stmt
pStmt = withSpan (choice stmtTypes) <?> "statement"
  where
    stmtTypes =
      [ pIf <?> "if-statement",
        pWhile <?> "while-loop",
        -- pFor,
        pReturn <?> "return",
        -- pBlock,
        Break <$ pKeyword "break" <* pSemi <?> "break",
        Continue <$ pKeyword "continue" <* pSemi <?> "continue",
        -- TODO: remove this later
        (pKeyword "print" *> (Print <$> pExpr <?> "expr to be printed") <* pSemi) <?> "print",
        pExprOrAssign
      ]

-- exprOrAssign   =>  exprStmt
--                 | assignment ;
pExprOrAssign :: Parser StmtKind
pExprOrAssign = (try pAssign <|> ExprStmt <$> pExpr) <* pSemi
  where
    pAssign :: Parser StmtKind
    pAssign = do
      v <- withSpan pIdentifier
      op <- pAssignOp
      let lhs = Spanned {val = Var (val v), span = span v}
      Assign (val v) <$> (mkRhs op lhs <$> pExpr)

    pAssignOp :: Parser (Spanned (Maybe BinOpKind))
    pAssignOp =
      (withSpan . choice)
        [ Nothing <$ pOperator "=",
          Just Add <$ pOperator "+=",
          Just Sub <$ pOperator "-=",
          Just Mul <$ pOperator "*=",
          Just Div <$ pOperator "/=",
          Just Mod <$ pOperator "%=",
          Just Pow <$ pOperator "^=",
          Just Land <$ pOperator "&&=",
          Just Lor <$ pOperator "||="
        ]

    mkRhs :: Spanned (Maybe BinOpKind) -> Expr -> Expr -> Expr
    mkRhs sop v e = case val sop of
      Nothing -> e
      Just op -> Spanned {val = rhs, span = span e}
        where
          rhs = Binary spannedOp v e
          spannedOp = Spanned {val = op, span = span sop}

-- varDecl        =>  "var" IDENTIFIER ( "=" expression )? ";" ;
pVarDecl :: Parser StmtKind
pVarDecl = pKeyword "var" *> (VarDecl <$> pIdentifier <*> pInitializer)
  where
    pInitializer :: Parser (Maybe Expr)
    pInitializer = (Nothing <$ pSemi) <|> (pOperator "=" *> (Just <$> pExpr <* pSemi))

-- block          =>  "{" declaration* "}" ;
pBlock :: Parser StmtKind
pBlock = undefined

-- ifStmt         =>  "if" "(" expression ")" statement ( "else" statement )? ;
pIf :: Parser StmtKind
pIf = pKeyword "if" *> (If <$> parenthesized pExpr <*> pStmt <*> pElse)
  where
    pElse :: Parser (Maybe Stmt)
    pElse = pKeyword "else" *> (Just <$> pStmt) <|> pure Nothing

-- whileStmt      =>  "while" "(" expression ")" statement ;
pWhile :: Parser StmtKind
pWhile = pKeyword "while" *> (While <$> parenthesized pExpr <*> pStmt <*> pure Nothing)

-- forStmt        =>  "for" "(" ( varDecl | exprOrAssign | ";" )
--                   expression? ";" exprOrAssign? ")" statement ;
-- TODO: implement this
pFor :: Parser StmtKind
pFor = undefined

-- returnStmt     =>  "return" expression? ";" ;
pReturn :: Parser StmtKind
pReturn = do
  ret <- withSpan $ pKeyword "return"
  Return <$> pRetVal (span ret)
  where
    pRetVal :: Span -> Parser Expr
    pRetVal s = (pExpr <* pSemi) <|> (nil s <$ pSemi)
    nil s = Spanned {val = Literal LNil, span = s}
