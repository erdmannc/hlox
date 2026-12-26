module Parser.Decl (pFunDecl, pClassDecl) where

-- This module defines the parsers for function and class declarations.
{-
  classDecl      =>  "class" IDENTIFIER "{" funDecl* "}" ;
  funDecl        =>  "fn" IDENTIFIER "(" parameters? ")" block ;

  parameters     =>  ( ( parameter "," )+ "/" "," )? parameter ( "," parameter )*
                     ( "," "*" ( "," parameter )* )?
  parameter      =>  IDENTIFIER ( "=" expression )? ;
-}

-- Note: The grammar is mutually recursive, as function bodies are blocks, which can in turn
-- contain declarations. Since modules must not import each other cyclically, the parsers
-- in this module do not import the block parser from Parser.Stmt, but are given it as
-- their argument.

import AST (Stmt, StmtKind)
import Parser.Core (Parser)

-- funDecl        =>  "fn" IDENTIFIER "(" parameters? ")" block ;
-- TODO: implement this and add it to pDeclaration
pFunDecl :: Parser Stmt -> Parser StmtKind
pFunDecl _pBlock = undefined

-- classDecl      =>  "class" IDENTIFIER "{" funDecl* "}" ;
-- TODO: implement this and add it to pDeclaration
pClassDecl :: Parser Stmt -> Parser StmtKind
pClassDecl _pBlock = undefined
