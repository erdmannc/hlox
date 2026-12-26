module Parser (parseProgram, parseExpr) where

-- This module is the entry point to parsing: it defines the parser for full programs and
-- provides functions to run parsers on source code, hiding the parser's internal state.
-- The parser modules build on each other in the following order:
--   Parser.Core   the type of parsers and how they produce spanned items
--   Parser.Lexer  tokens
--   Parser.Expr   expressions
--   Parser.Decl   function and class declarations
--   Parser.Stmt   statements, blocks, and the choice between all kinds of declarations
--   Parser        full programs

import AST (Expr, Program)
import Config (Config)
import Control.Monad.State (evalStateT)
import Data.Void (Void)
import Parser.Core (Parser)
import Parser.Expr (pExpr)
import Parser.Lexer (pSpace)
import Parser.Stmt (pDeclaration)
import Pos (SourcePos (..))
import Text.Megaparsec (ParseErrorBundle, eof, many, pos1, runParser, (<?>))

-- program        =>  declaration* EOF ;
pProgram :: Parser Program
pProgram = many pDeclaration

-- Parse source code with the given file name to a program
parseProgram :: Config -> String -> String -> Either (ParseErrorBundle String Void) Program
parseProgram = parseFully pProgram

-- Parse source code with the given file name to a single expression
parseExpr :: Config -> String -> String -> Either (ParseErrorBundle String Void) Expr
parseExpr = parseFully pExpr

-- Helper that runs a parser on the full source code, i.e. including any leading
-- whitespace (which token parsers do not consume) and up to the end of the file.
parseFully :: Parser a -> Config -> String -> String -> Either (ParseErrorBundle String Void) a
parseFully parser config fname = runParser (evalStateT full (config, initialPos)) fname
  where
    full = pSpace *> parser <* (eof <?> "EOF")
    initialPos = SourcePos {sourceName = fname, sourceLine = pos1, sourceColumn = pos1}
