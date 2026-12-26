module Parser.Core (Parser, withSpan) where

-- This module defines the type of all parsers as well as how they produce spanned items.

import Config (Config)
import Control.Monad.State (StateT, get)
import Data.Void (Void)
import Pos (SourcePos, Span (..), Spanned (..))
import Text.Megaparsec (Parsec, getSourcePos)
import Prelude hiding (span)

-- We use parsers consuming strings, without a custom error component,
-- that keep both the language configuration as well as the last source position
-- before whitespace as custom state.
-- The last source position before whitespace is used to construct AST items' spans
-- that don't include whitespace following the token.
type Parser = StateT (Config, SourcePos) (Parsec Void String)

-- parser combinator that parses a spanned version of a parsed item
withSpan :: Parser a -> Parser (Spanned a)
withSpan p = do
  from <- getSourcePos
  x <- p
  (_, to) <- get
  let s = Span {spanStart = from, spanEnd = to}
  return Spanned {val = x, span = s}
