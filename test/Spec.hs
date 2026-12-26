module Main where

-- This module tests the parser and the interpreter by running small programs.
-- To add a test, add a line to the appropriate list below.

import AST
import AST.Pretty (ppProgram)
import Config (Config (..), Stage (..), defaultConfig)
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.List (isInfixOf)
import Error (message)
import Interpreter.Expr (eval)
import Interpreter.Stmt (runProgram)
import Interpreter.Value (ExcFlow (..), emptyEnv, runInterp)
import Options (Command (..), parseArgs)
import Parser (parseExpr, parseProgram)
import Pos (SourcePos (..), Span (..), Spanned (..), mkPos)
import System.Exit (exitFailure)
import System.Timeout (timeout)
import Text.Megaparsec (errorBundlePretty)
import Prelude hiding (span)

-- The expected outcome: either the exact representation of the resulting value, or a part
-- of the resulting error message
data Expected = Gives String | Fails String
  deriving (Show)

-- A test consists of a description, a program to run, an expression to evaluate afterwards,
-- and its expected outcome
data Test = Test String (Either String Program) Expr Expected

main :: IO ()
main = do
  runResults <- mapM runTest $ exprTests ++ programTests ++ astTests
  checkResults <- sequence $ prettyTests ++ optionTests
  let results = runResults ++ checkResults
  putStrLn $ show (length $ filter id results) ++ " of " ++ show (length results) ++ " tests passed"
  unless (and results) exitFailure

-- Runs a single test, printing a message if it fails
runTest :: Test -> IO Bool
runTest (Test name program result expected) = do
  -- abort tests that don't terminate after 10 seconds
  finished <- timeout 10000000 $ try $ case program of
    Left err -> return $ Left err
    Right stmts -> do
      env <- emptyEnv defaultConfig
      res <- runInterp env (runProgram stmts >> eval result)
      let outcome = either (Left . excMessage) (Right . show) res
      -- make sure that exceptions due to lazy evaluation occur here
      length (either id id outcome) `seq` return outcome
  let (passed, actual) = case finished of
        Nothing -> (False, "timeout")
        Just (Left e) -> (False, "exception: " ++ show (e :: SomeException))
        Just (Right res) -> (matches expected res, show res)
  unless passed $
    putStrLn $
      "FAILED: " ++ name ++ "\n  expected: " ++ show expected ++ "\n  but got:  " ++ actual
  return passed
  where
    matches (Gives v) (Right v') = v == v'
    matches (Fails msg) (Left msg') = msg `isInfixOf` msg'
    matches _ _ = False

    excMessage (Err e) = message e
    excMessage (EBreak _) = "break"
    excMessage (EContinue _) = "continue"
    excMessage (EReturn _ _) = "return"

-- Checks a value that does not require running a program, printing a message if it is wrong
check :: (Eq a, Show a) => String -> a -> a -> IO Bool
check name actual expected = do
  unless (actual == expected) $
    putStrLn $
      "FAILED: " ++ name ++ "\n  expected: " ++ show expected ++ "\n  but got:  " ++ show actual
  return $ actual == expected

-- Tests of pretty-printing the AST
prettyTests :: [IO Bool]
prettyTests =
  [ pretty "a = 1 + 2 * b;" ["Assign a", "|- Add", "   |- 1", "   |- Mul", "      |- 2", "      |- Var b"],
    -- the line next to the first operand's children must continue to the second operand
    pretty
      "(1 - -2) / \"x\";"
      ["ExprStmt", "|- Div", "   |- Grouping", "   |  |- Sub", "   |     |- 1", "   |     |- Neg", "   |        |- 2", "   |- \"x\""],
    pretty "var a; var b = nil;" ["VarDecl a", "VarDecl b", "|- nil"],
    pretty
      "if (true) break; else a ? 1.5 : false;"
      ["If", "|- cond: true", "|- then: Break", "|- else: ExprStmt", "   |- Ternary", "      |- cond: Var a", "      |- then: 1.5", "      |- else: false"],
    pretty "while (a) return;" ["While", "|- cond: Var a", "|- body: Return", "   |- nil"],
    pretty "" [],
    check
      "pretty-print for-loop"
      (ppProgram [noSpan $ While (parsed "a") (noSpan $ Block [noSpan Continue, noSpan Break]) (Just $ noSpan $ Print $ parsed "1")])
      (unlines ["While", "|- cond: Var a", "|- body: Block", "|  |- Continue", "|  |- Break", "|- update: Print", "   |- 1"])
  ]
  where
    pretty code expected =
      check ("pretty-print " ++ code) (ppProgram <$> parse code) (Right $ unlines expected)
    parse = either (Left . errorBundlePretty) Right . parseProgram defaultConfig "test"

-- Tests of parsing the commandline arguments
optionTests :: [IO Bool]
optionTests =
  [ args [] $ Just $ Run defaultConfig Nothing,
    args ["a.lox"] $ Just $ Run defaultConfig (Just "a.lox"),
    args ["--print-ast", "a.lox"] $ Just $ Run defaultConfig {printAST = True} (Just "a.lox"),
    args ["a.lox", "--stop-after=parsing"] $
      Just (Run defaultConfig {lastStage = Parsing} (Just "a.lox")),
    -- switches have both variants, and the last one wins
    args ["--nested-comments"] $ Just $ Run defaultConfig {nestedComments = True} Nothing,
    args ["--no-nested-comments"] $ Just $ Run defaultConfig {nestedComments = False} Nothing,
    args ["--allow-redeclaration"] $ Just $ Run defaultConfig {allowRedeclaration = True} Nothing,
    args ["--no-allow-redeclaration"] $
      Just (Run defaultConfig {allowRedeclaration = False} Nothing),
    args ["--no-print-ast"] $ Just $ Run defaultConfig {printAST = False} Nothing,
    args ["--print-ast", "--no-print-ast"] $ Just $ Run defaultConfig {printAST = False} Nothing,
    args ["--no-print-ast", "--print-ast"] $ Just $ Run defaultConfig {printAST = True} Nothing,
    args ["--stop-after", "execution"] $ Just $ Run defaultConfig Nothing,
    args ["--print-ast", "--help"] $ Just ShowHelp,
    args ["--stop-after=lexing"] Nothing,
    args ["--stop-after"] Nothing,
    args ["--unknown"] Nothing,
    args ["a.lox", "b.lox"] Nothing
  ]
  where
    args as = check ("arguments " ++ unwords as) $ either (const Nothing) Just $ parseArgs as

-- Tests that evaluate a single expression
exprTests :: [Test]
exprTests =
  [ -- literals
    expr "12" $ Gives "12",
    expr "1.5" $ Gives "1.5",
    expr "1e3" $ Gives "1000.0",
    expr "16777217.0" $ Gives "1.6777217e7",
    expr "true" $ Gives "true",
    expr "false" $ Gives "false",
    expr "nil" $ Gives "nil",
    expr "\"a\"" $ Gives "\"a\"",
    expr "9223372036854775807" $ Gives "9223372036854775807",
    expr "9223372036854775808" $ Fails "integer literal is too large",
    -- whitespace, comments, and operators without whitespace
    expr "  ( 1 )  " $ Gives "1",
    expr "( /* a /* nested */ comment */ 1 + 2 ) * 3 // end" $ Gives "9",
    expr "1 + -2" $ Gives "-1",
    expr "1+-2" $ Gives "-1",
    expr "1==-1" $ Gives "false",
    expr "true||!true" $ Gives "true",
    -- precedence and associativity
    expr "1 + 2 * 3" $ Gives "7",
    expr "10 - 3 - 2" $ Gives "5",
    expr "2^3^2" $ Gives "512",
    expr "-2^2" $ Gives "-4",
    expr "2^3*2" $ Gives "16",
    expr "2 * -3" $ Gives "-6",
    expr "!!true" $ Gives "true",
    expr "--1" $ Gives "1",
    expr "1 == 1 == true" $ Gives "true",
    expr "true ? 1 : false ? 2 : 3" $ Gives "1",
    expr "1 ? 2 : 3" $ Fails "TypeError",
    -- arithmetic
    expr "7 / 2" $ Gives "3",
    expr "7 % 2" $ Gives "1",
    expr "7 / -1" $ Gives "-7",
    expr "1 / 0" $ Fails "RuntimeError: division by zero",
    expr "1 % 0" $ Fails "RuntimeError: modulo by zero",
    expr "2 ^ -1" $ Fails "RuntimeError: negative exponent",
    expr "1 + 1.5" $ Gives "2.5",
    expr "2 ^ -1.0" $ Gives "0.5",
    expr "5 % 2.0" $ Fails "invalid operator % for types int and float",
    expr "\"a\" + \"b\"" $ Gives "\"ab\"",
    expr "\"a\" + 1" $ Fails "invalid operator + for types str and int",
    -- comparisons
    expr "1 < 1.5" $ Gives "true",
    expr "1 >= 1" $ Gives "true",
    expr "1 == 1.0" $ Gives "true",
    expr "\"a\" == 1" $ Gives "false",
    expr "nil != 1" $ Gives "true",
    expr "1 > \"a\"" $ Fails "invalid operator > for types int and str",
    expr "0.0/0.0 > 1.0" $ Gives "false",
    expr "0.0/0.0 != 0.0/0.0" $ Gives "true",
    -- logical operators only evaluate their right operand if necessary
    expr "true || x" $ Gives "true",
    expr "false && x" $ Gives "false",
    expr "true && x" $ Fails "undeclared variable 'x'",
    expr "true && 1" $ Fails "invalid operator && for types bool and int",
    -- parser errors
    expr "1 +" $ Fails "unexpected end of input",
    expr "1 + while" $ Fails "unexpected keyword 'while'",
    expr "truest" $ Fails "undeclared variable 'truest'"
  ]

-- Tests that run a program and then evaluate an expression
programTests :: [Test]
programTests =
  [ prog "" "1" $ Gives "1",
    prog "// comment" "1" $ Gives "1",
    prog "var a = 1; var b; b = a + 1;" "b" $ Gives "2",
    prog "var a = 1; a += 2; a *= 5; a -= 1; a /= 2; a %= 4; a ^= 2;" "a" $ Gives "9",
    prog "var a = true; a &&= false;" "a" $ Gives "false",
    prog "var a = true; a ||= x;" "a" $ Gives "true",
    prog "var iffy = 1; iffy = 2;" "iffy" $ Gives "2",
    prog "var a;" "a" $ Fails "uninitialized variable 'a'",
    prog "a = 1;" "1" $ Fails "assign to undeclared variable 'a'",
    prog "var a = 1; var a = 2;" "a" $ Fails "redeclare variable 'a'",
    prog "var a = 1 / 0;" "1" $ Fails "division by zero",
    prog "var a = 0; if ( a == 0 ) a = 1; else a = 2;" "a" $ Gives "1",
    prog "var a = 0; if (a != 0) a = 1; else a = 2;" "a" $ Gives "2",
    prog "if (1) 2;" "1" $ Fails "if-condition must evaluate to bool",
    prog "var a = 0; while (a < 1000) a += 1;" "a" $ Gives "1000",
    prog "while (true) break;" "1" $ Gives "1",
    prog "while (true) x;" "1" $ Fails "undeclared variable 'x'",
    prog "break;" "1" $ Fails "break",
    prog "continue;" "1" $ Fails "continue",
    prog "var print = 1;" "1" $ Fails "unexpected keyword 'print'",
    prog "var a = 1" "1" $ Fails "expecting ';'"
  ]

-- Tests of blocks and for-loops, whose AST is built by hand
-- TODO: write these as source code once blocks and for-loops can be parsed
astTests :: [Test]
astTests =
  [ ast "shadowing" [decl "a" (int 1), block [decl "a" (int 2), assign "a" (int 3)]] "a" $
      Gives "1",
    ast "assigning to an outer variable" [decl "a" (int 1), block [assign "a" (int 3)]] "a" $
      Gives "3",
    ast "block variables are not visible outside" [block [decl "a" (int 1)]] "a" $
      Fails "undeclared variable 'a'",
    ast "redeclaration in a block" [block [decl "a" (int 1), decl "a" (int 2)]] "1" $
      Fails "redeclare variable 'a'",
    ast
      "redeclaration after a nested block"
      [block [decl "a" (int 1), block [decl "a" (int 2)], decl "a" (int 3)]]
      "1"
      $ Fails "redeclare variable 'a'",
    ast "declaration in a loop body" (counting [decl "a" (int 1)] Nothing) "n" $ Gives "5",
    ast "break restores the scope" [decl "a" (int 1), while [decl "a" (int 2), break']] "a" $
      Gives "1",
    ast "continue skips the rest of the body" (counting [skipAt 3, increment "k"] Nothing) "k" $
      Gives "4",
    ast "for-loop runs its update" (for [increment "k"]) "k" $ Gives "5",
    ast "for-loop runs its update after continue" (for [skipAt 2, increment "k"]) "k" $
      Gives "4",
    ast "for-loop does not run its update after break" (for [when' 2 Break]) "n" $ Gives "2"
  ]
  where
    int = noSpan . Literal . LInt
    var = noSpan . Var
    binary op l r = noSpan $ Binary (noSpan op) l r
    decl v = noSpan . VarDecl v . Just
    assign v = noSpan . Assign v
    increment v = assign v $ binary Add (var v) (int 1)
    block = noSpan . Block
    break' = noSpan Break
    when' n stmt = noSpan $ If (binary Equal (var "n") (int n)) (noSpan stmt) Nothing
    skipAt n = when' n Continue
    while body = noSpan $ While (noSpan $ Literal LTrue) (block body) Nothing
    -- loops with n going from 0 to 5, incrementing it either in the body or as an update
    loop body update =
      [ decl "n" (int 0),
        decl "k" (int 0),
        noSpan $ While (binary Less (var "n") (int 5)) (block body) update
      ]
    counting body = loop (increment "n" : body)
    for body = loop body (Just $ increment "n")

-- Helpers that construct the different kinds of tests
expr :: String -> Expected -> Test
expr code = prog' code (parseExpr defaultConfig "test" code)
  where
    prog' name (Left err) = Test name (Left $ errorBundlePretty err) (noSpan $ Literal LNil)
    prog' name (Right e) = Test name (Right []) e

prog :: String -> String -> Expected -> Test
prog code result = Test code program (parsed result)
  where
    program = either (Left . errorBundlePretty) Right $ parseProgram defaultConfig "test" code

ast :: String -> Program -> String -> Expected -> Test
ast name program result = Test name (Right program) (parsed result)

-- Helper that parses an expression which is known to be valid
parsed :: String -> Expr
parsed = either (error . errorBundlePretty) id . parseExpr defaultConfig "test"

-- Helper that adds a dummy span to an AST item
noSpan :: a -> Spanned a
noSpan x = Spanned {val = x, span = Span {spanStart = pos, spanEnd = pos}}
  where
    pos = SourcePos {sourceName = "test", sourceLine = mkPos 1, sourceColumn = mkPos 1}
