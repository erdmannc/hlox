module Config (Config (..), Stage (..), defaultConfig) where

-- This module defines the configuration of the language and the interpreter.

-- The stages of running a program, in the order in which they are executed
data Stage = Parsing | Execution
  deriving (Eq, Ord, Show)

data Config = Config
  { nestedComments :: Bool,
    allowRedeclaration :: Bool,
    -- whether to pretty-print the AST after parsing
    printAST :: Bool,
    -- the last stage to execute, i.e. all later ones are skipped
    lastStage :: Stage
  }
  deriving (Eq, Show)

defaultConfig :: Config
defaultConfig =
  Config
    { nestedComments = True,
      allowRedeclaration = False,
      printAST = False,
      lastStage = Execution
    }
