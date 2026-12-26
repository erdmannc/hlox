module Parser.Lexer
  ( pSpace,
    pSymbol,
    pOperator,
    pKeyword,
    pStringLiteral,
    pInteger,
    pFloat,
    pIdentifier,
    isIdentChar,
    parenthesized,
    braced,
    bracketed,
  )
where

-- This module defines the lexer, which, in the following, consists of a set of
-- parsers for each type of token.
-- Following the parsec convention, token parsers also consume any whitespace after
-- a token, but none before it (meaning that the top-level parser should also
-- consume any preceding whitespace).

import Config (Parser, nestedComments)
import Control.Monad (guard)
import Control.Monad.State (get, put)
import Data.Char (isAlphaNum)
import Parser.Pos (getSourcePos, mkPos, sourceColumn, unPos)
import Text.Megaparsec
  ( MonadParsec (notFollowedBy),
    between,
    manyTill,
    satisfy,
    takeWhileP,
    try,
    (<?>),
    (<|>),
  )
import Text.Megaparsec.Char (char, letterChar, space1, string)
import qualified Text.Megaparsec.Char.Lexer as L

-- lexer that consumes space, i.e. whitespace or comments
pSpace :: Parser ()
pSpace = do
  (config, _) <- get
  pos <- getSourcePos
  let pos' = pos {sourceColumn = mkPos $ unPos (sourceColumn pos) - 1}
  put (config, pos')
  L.space
    space1
    (L.skipLineComment "//")
    (blockComment (nestedComments config) "/*" "*/")
  where
    blockComment :: Bool -> String -> String -> Parser ()
    blockComment nested
      | nested = L.skipBlockCommentNested
      | otherwise = L.skipBlockComment

-- convenience parser combinator that parses a token as well as any space following it
lexeme :: Parser a -> Parser a
lexeme = L.lexeme pSpace

-- parser for a fixed given symbol, returning the consumed string
pSymbol :: String -> Parser String
pSymbol s = L.symbol pSpace s <?> "'" ++ s ++ "'"

-- parser for a fixed given keyword
pKeyword :: String -> Parser String
pKeyword kw =
  lexeme (try (string kw <* notFollowedBy (satisfy isIdentChar))) <?> "'" ++ kw ++ "'"

-- parser for a fixed given operator
pOperator :: String -> Parser String
pOperator op =
  -- whenever an operator is a prefix of another one, the longer one continues with '=',
  -- so this is the only character to rule out (again, before consuming whitespace).
  -- anything else may start the next operand, e.g. in 1+-2
  lexeme (try (string op <* notFollowedBy (char '='))) <?> "'" ++ op ++ "'"

-- parser for a string literal, returning the literal without enclosing quotes
pStringLiteral :: Parser String
pStringLiteral = lexeme (quote *> manyTill L.charLiteral quote) <?> "string literal"
  where
    quote = char '"'

-- parser for integer literals
-- TODO: do we also need one for unsigned literals?
pInteger :: (Num a) => Parser a
pInteger = L.signed pSpace (lexeme L.decimal) <?> "integer literal"

-- parser for float literals, which require a decimal point or an exponent.
-- this backtracks, so that integers can still be parsed as such.
-- NOTE: this conversion is unsafe in the sense that it can silently round to 0 or infinity
pFloat :: (RealFloat a) => Parser a
pFloat = try (L.signed pSpace (lexeme L.float)) <?> "float literal"

-- helper that determines which characters are valid in an identifier's tail
isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_'

-- parser for a (non-reserved) identifier
pIdentifier :: Parser String
pIdentifier = do
  ident <- lexeme ((:) <$> firstLetter <*> letters) <?> "identifier"
  guard (ident `notElem` reservedKeywords)
  return ident
  where
    firstLetter = letterChar <|> char '_'
    letters = takeWhileP Nothing isIdentChar

-- parser combinators for parenthesized items
parenthesized, braced, bracketed :: Parser a -> Parser a
parenthesized = between (pSymbol "(") (pSymbol ")")
braced = between (pSymbol "{") (pSymbol "}")
bracketed = between (pSymbol "[") (pSymbol "]")

-- the list of reserved keywords that must not be parsed as an identifier
reservedKeywords :: [String]
reservedKeywords =
  [ "true",
    "false",
    "nil",
    "this",
    "super",
    "var",
    "if",
    "else",
    "for",
    "while",
    "return",
    "continue",
    "break",
    "fn",
    "class",
    -- TODO: remove this later
    "print"
  ]
