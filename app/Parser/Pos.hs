module Parser.Pos
  ( SourcePos,
    Spanned (..),
    Span (..),
    WithSpan (..),
    getSourcePos,
    mkPos,
    unPos,
    withSpan,
    sourceColumn,
    sourceLine,
  )
where

-- This module defines datatypes and utilities for positions in the source code
-- as well as spans that AST items have.

import Config (Parser)
import Control.Monad.State (get)
import Text.Megaparsec (getSourcePos, sourceColumn, sourceLine)
import Text.Megaparsec.Pos (SourcePos, mkPos, unPos)
import Prelude hiding (span)

-- Helper datatypes and accessor functions for AST items' positional information.
type Pos = SourcePos

data Span = Span {spanStart :: Pos, spanEnd :: Pos}
  deriving (Show)

class WithSpan a where
  start :: a -> Pos
  end :: a -> Pos

data Spanned a = Spanned {val :: a, span :: Span}

instance WithSpan (Spanned a) where
  start = spanStart . span
  end = spanEnd . span

-- if AST items can be compared, their spanned versions are compared by only
-- comparing the underlying items, ignoring their spans.
-- This is useful e.g. to compare operators.
instance (Eq a) => Eq (Spanned a) where
  Spanned {val = x} == Spanned {val = y} = x == y

-- support pretty-printing of spanned AST items whenever the item can be printed
instance (Show a) => Show (Spanned a) where
  showsPrec d = showsPrec d . val

-- parser combinator that parses a spanned version of a parsed item
withSpan :: Parser a -> Parser (Spanned a)
withSpan p = do
  from <- getSourcePos
  x <- p
  (_, to) <- get
  let s = Span {spanStart = from, spanEnd = to}
  return Spanned {val = x, span = s}
