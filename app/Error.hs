module Error
  ( Error,
    message,
    typeError,
    nameError,
    runtimeError,
    ppError,
  )
where

-- This module defines the main error datatype, how to pretty-print errors,
-- as well as convenience functions to create and inspect errors.
-- Note that since errors are meant to be displayed, all indices are 1-based.

import Data.List (intercalate)
import Pos (Span, WithSpan (..), sourceColumn, sourceLine, spanEnd, spanStart, unPos)
import Text.Megaparsec.Pos (sourcePosPretty)
import Text.Printf (printf)
import Prelude hiding (span)

data Error = Error Span String

message :: Error -> String
message (Error _ msg) = msg

instance WithSpan Error where
  start (Error span _) = spanStart span
  end (Error span _) = spanEnd span

-- Helper that produces a function for generating errors of a certain type
errType :: String -> Span -> String -> Error
errType t span msg = Error span (t ++ ": " ++ msg)

-- Wrappers that quickly produce an error of a certain type
typeError, nameError, runtimeError :: Span -> String -> Error
typeError = errType "TypeError"
nameError = errType "NameError"
runtimeError = errType "RuntimeError"

ppError :: Error -> String -> String
ppError e@(Error _ msg) code = header ++ "\n" ++ excerpts ++ "\n" ++ msg
  where
    -- extract the erroneous code lines
    lineStart = unPos $ sourceLine $ start e
    lineEnd = unPos $ sourceLine $ end e
    errLineNos = [lineStart .. lineEnd]
    errLines = take (lineEnd - lineStart + 1) $ drop (lineStart - 1) $ lines code
    -- and construct the erroneous columns for each line
    errColumns
      | length errLines == 1 = [(cStart, cEnd)]
      | otherwise = first : middle ++ [final]
      where
        cStart = unPos $ sourceColumn $ start e
        cEnd = unPos $ sourceColumn $ end e
        first = (cStart, lastNonemptyCol $ head errLines)
        final = (firstNonemptyCol $ last errLines, cEnd)
        middle = map (\l -> (firstNonemptyCol l, lastNonemptyCol l)) (init $ tail errLines)
    -- so that we can create underlines in these columns
    underlines = map mkUnderline errColumns
      where
        mkUnderline :: (Int, Int) -> String
        mkUnderline (frm, to) = replicate (frm - 1) ' ' ++ replicate (to - frm) '^' ++ "^"
    -- now construct the actual error pretty-print:
    -- first a header displaying the (first) location of the error
    header = sourcePosPretty (start e) ++ ":"
    -- then each erroneous line with its underline and some padding before it
    padlen = length $ show lineEnd
    excerpts = intercalate "\n" $ zipWith3 excerpt errLineNos errLines underlines
      where
        pad = replicate padlen ' ' ++ " | "
        excerpt lineno line underline = pad ++ "\n" ++ errLine ++ "\n" ++ pad ++ underline
          where
            errLine = printf ("%" ++ show padlen ++ "d | ") lineno ++ line

-- Helpers that find the first / last non-whitespace column in a line
firstNonemptyCol, lastNonemptyCol :: String -> Int
firstNonemptyCol = (+ 1) . length . takeWhile (`elem` " \t\n")
lastNonemptyCol line = length line - firstNonemptyCol (reverse line) + 1
