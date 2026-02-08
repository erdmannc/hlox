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
import Data.Scientific (toRealFloat)
import Parser.Pos (getSourcePos, mkPos, sourceColumn, unPos)
import Text.Megaparsec
  ( MonadParsec (notFollowedBy),
    between,
    manyTill,
    satisfy,
    takeWhileP,
    (<?>),
    (<|>),
  )
import Text.Megaparsec.Char (char, letterChar, space1)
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
-- TODO: for now, this does not allow parsing this like 1 + -2, which it probably should ...
pKeyword :: String -> Parser String
pKeyword kw = pSymbol kw <* notFollowedBy (satisfy isIdentChar)

-- parser for a fixed given operator
pOperator :: String -> Parser String
pOperator op = pSymbol op <* notFollowedBy (satisfy (`elem` "+-*/^%=!&|<>?:"))

-- parser for a string literal, returning the literal without enclosing quotes
pStringLiteral :: Parser String
pStringLiteral = lexeme (quote *> manyTill L.charLiteral quote) <?> "string literal"
  where
    quote = char '"'

-- parser for integer literals
-- TODO: do we also need one for unsigned literals?
pInteger :: (Num a) => Parser a
pInteger = L.signed pSpace (lexeme L.decimal) <?> "integer literal"

-- parser for float literals
-- NOTE: this conversion is unsafe in the sense that it can silently round to 0 or infinity
pFloat :: (RealFloat a) => Parser a
pFloat = toRealFloat <$> L.signed pSpace (lexeme L.scientific) <?> "float literal"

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
parenthesized = lexeme . between (char '(') (char ')')
braced = lexeme . between (char '{') (char '}')
bracketed = lexeme . between (char '[') (char ']')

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
