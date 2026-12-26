module Config (Parser, Config (..), defaultConfig) where

import Control.Monad.State (StateT)
import Data.Void (Void)
import Text.Megaparsec (Parsec, SourcePos)

data Config = Config
  {nestedComments :: Bool, allowRedeclaration :: Bool}
  deriving (Show)

-- We use parsers consuming strings, without a custom error component,
-- that keep both the language configuration as well as the last source position
-- before whitespace as custom state.
-- The last source position before whitespace is used to construct AST items' spans
-- that don't include whitespace following the token.
type Parser = StateT (Config, SourcePos) (Parsec Void String)

defaultConfig :: Config
defaultConfig = Config {nestedComments = True, allowRedeclaration = False}
