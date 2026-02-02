module Config (Parser, Config (..), defaultConfig) where

import Control.Monad.Reader (ReaderT)
import Data.Void (Void)
import Text.Megaparsec (Parsec)


data Config = Config
  {nestedComments :: Bool}

-- we use parsers consuming strings, without a custom error component,
-- and that are able to access the language config
type Parser = ReaderT Config (Parsec Void String)

-- instance Default Config where
defaultConfig :: Config
defaultConfig = Config {nestedComments = True}
