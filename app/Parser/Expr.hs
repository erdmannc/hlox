module Parser.Expr (pExpr) where

-- This module defines the parser for expressions.
-- We use the following unambiguous grammar to encode operator precedence
-- which can be parsed with recursive descent
--
-- expression  =>  lambda
--               | ternary ;
-- lambda      =>  "fun" "(" parameters? ")" block ;  (for parameters and block see stmts)
-- ternary     =>  disjunction "?" comparison ":" ternary
--               | disjunction
-- disjunction =>  conjunction ( "||" conjunction )* ;
-- conjunction =>  equality ( "&&" equality )* ;
-- equality    =>  comparison ( ( "!=" | "==" ) comparison )* ;
-- comparison  =>  term ( ( ">" | ">=" | "<" | "<=" ) term )* ;
-- term        =>  factor ( ( "-" | "+" ) factor )* ;
-- factor      =>  power ( ( "/" | "*" | "%" ) power )* ;
-- power       =>  unary ( "^" unary)? ;
-- unary       =>  ( "!" | "-" ) unary
--               | call ;
-- call        =>  primary ( "(" arguments? ")" )* ;
-- primary     =>  NUMBER
--               | STRING
--               | "true"
--               | "false"
--               | "nil"
--               | IDENTIFIER
--               | tuple
--               | "(" expression ")" ;
-- tuple       =>  "(" ( expression "," )
--               | ( expression ( "," expression)+ ","? ")" ;
-- arguments   =>  argument ( "," argument )* ;
-- argument    => ( IDENTIFIER "=" )? expression ;

import AST
  ( BinOpKind (..),
    Expr,
    ExprKind (..),
    Literal (..),
    UnOpKind (..),
  )
import Config (Parser)
import Parser.Lexer
  ( pIdentifier,
    pInteger,
    pFloat,
    pKeyword,
    pStringLiteral,
    pOperator,
    parenthesized,
  )
import Parser.Pos (Span (..), Spanned (..), spanEnd, spanStart, withSpan, WithSpan (..))
import Text.Megaparsec (choice, notFollowedBy, (<?>), (<|>))
import Text.Megaparsec.Char (char)
import Prelude hiding (span)

pExpr :: Parser Expr
pExpr = pTernary <?> "expression"

-- helper parser combinator that modifies the resulting span of a parsed item
-- to start at the given item.
-- this is useful when a part of a composite expression has already been parsed.
joinSpan' :: Spanned a -> Parser (Spanned b) -> Parser (Spanned b)
joinSpan' x p = do
  res <- p
  let s = Span {spanStart = start x, spanEnd = end res}
  return Spanned {val = val res, span = s}

joinSpan :: Spanned a -> Parser b -> Parser (Spanned b)
joinSpan x = joinSpan' x . withSpan

-- helper parser combinator that tries to extend a given expression to a chain of binary
-- operations using a given parser for a binary operation.
-- specifically, the parser should take an expression as its first operand
-- and then parse the binary expression.
-- if this succeeds, the chain is extended by recursively continuing this process.
-- otherwise, the expression is returned as is, as the chain cannot be extended.
pExtend :: (Expr -> Parser Expr) -> Expr -> Parser Expr
pExtend pSingle lhs = (pSingle lhs >>= pExtend pSingle) <|> return lhs <?> "binary operator"

-- ternary     =>  disjunction "?" comparison ":" ternary
--               | disjunction
pTernary :: Parser Expr
pTernary = do
  d <- pDisjunction
  joinSpan d (pRest d <?> "?") <|> return d
  where
    pRest cond = Ternary cond <$> (pOperator "?" *> pComparison) <*> (pOperator ":" *> pTernary)

-- disjunction =>  conjunction ( "||" conjunction )* ;
pDisjunction :: Parser Expr
pDisjunction = do
  c <- pConjunction
  pExtend pSingle c
  where
    pOr = withSpan $ Lor <$ pOperator "||" <* notFollowedBy (char '=')
    pSingle left = joinSpan left $ flip Binary left <$> pOr <*> pConjunction

-- conjunction =>  equality ( "&&" equality )* ;
pConjunction :: Parser Expr
pConjunction = do
  e <- pEquality
  pExtend pSingle e
  where
    pAnd = withSpan $ Land <$ pOperator "&&" <* notFollowedBy (char '=')
    pSingle left = joinSpan left $ flip Binary left <$> pAnd <*> pEquality

-- equality    =>  comparison ( ( "!=" | "==" ) comparison )* ;
pEquality :: Parser Expr
pEquality = do
  c <- pComparison
  pExtend pSingle c
  where
    pOp = withSpan $ (Equal <$ pOperator "==") <|> (Nequal <$ pOperator "!=")
    pSingle left = joinSpan left $ flip Binary left <$> pOp <*> pEquality

-- comparison  =>  term ( ( ">" | ">=" | "<" | "<=" ) term )* ;
pComparison :: Parser Expr
pComparison = do
  t <- pTerm
  pExtend pSingle t
  where
    pOp =
      withSpan $
        choice
          [ Gequal <$ pOperator ">=",
            Greater <$ pOperator ">",
            Lequal <$ pOperator "<=",
            Less <$ pOperator "<"
          ]
    pSingle left = joinSpan left $ flip Binary left <$> pOp <*> pTerm

-- term        =>  factor ( ( "-" | "+" ) factor )* ;
pTerm :: Parser Expr
pTerm = do
  f <- pFactor
  pExtend pSingle f
  where
    ops = [Add <$ pOperator "+", Sub <$ pOperator "-"]
    pOp = withSpan $ choice $ map (<* notFollowedBy (char '=')) ops
    pSingle left = joinSpan left $ flip Binary left <$> pOp <*> pFactor

-- factor      =>  power ( ( "/" | "*" | "%" ) power )* ;
pFactor :: Parser Expr
pFactor = do
  p <- pPower
  pExtend pSingle p
  where
    ops = [Mul <$ pOperator "*", Div <$ pOperator "/", Mod <$ pOperator "%"]
    pOp = withSpan $ choice $ map (<* notFollowedBy (char '=')) ops
    pSingle left = joinSpan left $ flip Binary left <$> pOp <*> pPower

-- power       =>  unary ( "^" unary)? ;
pPower :: Parser Expr
pPower = do
  u <- pUnary
  pExtend pSingle u
  where
    pPow = withSpan $ Pow <$ pOperator "^" <* notFollowedBy (char '=')
    pSingle left = joinSpan left $ flip Binary left <$> pPow <*> pUnary

-- unary       =>  ( "!" | "-" ) unary
--               | call ;
pUnary :: Parser Expr
pUnary = withSpan (Unary <$> pOp <*> pPrimary) <|> pPrimary
  where
    ops = [Not <$ pOperator "!", Neg <$ pOperator "-"]
    pOp = withSpan $ choice $ map (<* notFollowedBy (char '=')) ops

-- primary     =>  NUMBER
--               | STRING
--               | "true"
--               | "false"
--               | "nil"
--               | IDENTIFIER
--               | tuple
--               | "(" expression ")" ;
pPrimary :: Parser Expr
pPrimary =
  withSpan $
    choice
      [ Literal <$> pLiteral,
        Var <$> pIdentifier,
        Grouping <$> parenthesized pExpr
      ]

pLiteral :: Parser Literal
pLiteral =
  choice
    [ LInt <$> pInteger,
      LFloat <$> pFloat,
      LStr <$> pStringLiteral,
      LTrue <$ pKeyword "true",
      LFalse <$ pKeyword "true",
      LNil <$ pKeyword "nil"
    ]
