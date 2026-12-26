module Config (Config (..), defaultConfig) where

-- This module defines the configuration of the language.

data Config = Config
  {nestedComments :: Bool, allowRedeclaration :: Bool}
  deriving (Show)

defaultConfig :: Config
defaultConfig = Config {nestedComments = True, allowRedeclaration = False}
