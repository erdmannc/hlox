module Options (Command (..), parseArgs, usage) where

-- This module defines the commandline arguments and how they affect the configuration.

import Config (Config (..), Stage (..), defaultConfig)
import Control.Monad (foldM)
import Data.List (intercalate)
import System.Console.GetOpt (ArgDescr (..), ArgOrder (..), OptDescr (..), getOpt, usageInfo)

-- What to do according to the commandline arguments: either show the usage information, or
-- run the given file (or the REPL if there is none)
data Command = ShowHelp | Run Config (Maybe FilePath)
  deriving (Eq, Show)

-- An option either modifies the configuration, fails due to an invalid argument, or
-- requests to show the usage information
data Option = Help | Modify (Config -> Either String Config)

options :: [OptDescr Option]
options =
  [Option "h" ["help"] (NoArg Help) "show this message"]
    ++ switch "nested-comments" nestedComments (\b c -> c {nestedComments = b}) "allow nesting block comments"
    ++ switch "allow-redeclaration" allowRedeclaration (\b c -> c {allowRedeclaration = b}) "allow declaring a variable again in the same scope"
    ++ switch "print-ast" printAST (\b c -> c {printAST = b}) "print the AST after parsing"
    ++ [ Option "" ["stop-after"] (ReqArg (Modify . stopAfter) "STAGE") $
           "skip all stages after the given one (" ++ stageNames ++ ")"
       ]
  where
    -- a boolean option, given by its name, how to get and set it, and its description.
    -- this always has both a --<name> and a --no-<name> variant, regardless of the default.
    -- if several are given, the last one wins
    switch name get set description =
      [ Option "" [name] (NoArg $ Modify $ Right . set True) $
          description ++ " (default: " ++ (if get defaultConfig then "on" else "off") ++ ")",
        Option "" ["no-" ++ name] (NoArg $ Modify $ Right . set False) ""
      ]
    stopAfter name c = case lookup name stages of
      Just stage -> Right c {lastStage = stage}
      Nothing -> Left $ "invalid stage '" ++ name ++ "', must be one of: " ++ stageNames ++ "\n"
    stageNames = intercalate ", " $ map fst stages

-- The names of all stages on the commandline
stages :: [(String, Stage)]
stages = [("parsing", Parsing), ("execution", Execution)]

-- Parses the commandline arguments, returning an error message if they are invalid
parseArgs :: [String] -> Either String Command
parseArgs args = case getOpt Permute options args of
  (_, _, errs@(_ : _)) -> Left $ concat errs
  (opts, files, [])
    | or [True | Help <- opts] -> Right ShowHelp
    | otherwise -> do
        config <- foldM (\c f -> f c) defaultConfig [f | Modify f <- opts]
        case files of
          [] -> Right $ Run config Nothing
          [file] -> Right $ Run config $ Just file
          _ -> Left "expected at most one file\n"

usage :: String
usage = usageInfo "usage: hlox [OPTIONS] [FILE]\n\nStarts a REPL if no file is given.\n" options
