module Parser.Lexer
  ( space,
    symbol,
    keyword,
    stringLiteral,
    integer,
    float,
    identifier,
  )
where

-- This module defines the lexer, which, in the following, consists of a set of
-- parsers for each type of token.
-- Following the parsec convention, token parsers also consume any whitespace after
-- a token, but none before it (meaning that the top-level parser should also
-- consume any preceding whitespace).

import Config (Parser, nestedComments)
import Control.Monad (guard)
import Control.Monad.Reader (ask)
import Data.Scientific (toRealFloat)
import Text.Megaparsec (manyTill, MonadParsec (notFollowedBy), (<?>), takeWhileP, (<|>))
import Data.Char (isAlphaNum)
import Text.Megaparsec.Char (char, space1, alphaNumChar, letterChar)
import qualified Text.Megaparsec.Char.Lexer as L

-- lexer that consumes space, i.e. whitespace or comments
space :: Parser ()
space = do
  config <- ask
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
lexeme = L.lexeme space

-- parser for a fixed given symbol, returning the consumed string
symbol :: String -> Parser String
symbol s = L.symbol space s <?> "'" ++ s ++ "'"

-- parser for a fixed given keyword
keyword :: String -> Parser String
keyword kw = symbol kw <* notFollowedBy alphaNumChar

-- parser for a string literal, returning the literal without enclosing quotes
stringLiteral :: Parser String
stringLiteral = quote *> manyTill L.charLiteral quote <?> "string literal"
  where
    quote = char '"'

-- parser for integer literals
-- TODO: do we also need one for unsigned literals?
integer :: (Num a) => Parser a
integer = L.signed space (lexeme L.decimal) <?> "integer literal"

-- parser for float literals
-- NOTE: this conversion is unsafe in the sense that it can silently round to 0 or infinity
float :: (RealFloat a) => Parser a
float = toRealFloat <$> L.signed space (lexeme L.scientific) <?> "float literal"

-- parser for a (non-reserved) identifier
identifier :: Parser String
identifier = do
  ident <- (:) <$> firstLetter <*> letters <?> "identifier"
  guard (ident `notElem` reservedKeywords)
  return ident
    where
      firstLetter = letterChar <|> char '_'
      letters = takeWhileP Nothing (\c -> isAlphaNum c || c == '_')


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
    "class"
  ]
