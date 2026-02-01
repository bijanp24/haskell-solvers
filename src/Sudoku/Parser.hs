module Sudoku.Parser
  ( parseSudoku
  ) where

import Sudoku.Types (Board)
import Sudoku.Board (mkBoard)

-- | Parse a sudoku string. Digits 1-9 are fixed; '.' or '0' are empty.
--   Ignores whitespace, newlines, and other characters.
parseSudoku :: String -> Board
parseSudoku s =
  let filtered = concatMap parseChar s
  in  if length filtered /= 81
      then error $ "parseSudoku: expected 81 cells, got " ++ show (length filtered)
      else mkBoard filtered
  where
    parseChar c
      | c >= '1' && c <= '9' = [Just (read [c])]
      | c == '.' || c == '0' = [Nothing]
      | c == ' ' || c == '\n' || c == '\r' || c == '|' || c == '-' || c == '+' = []
      | otherwise = []
