module Sudoku.Solver
  ( solveSudoku
  ) where

import Sudoku.Types
import Sudoku.Board (isSolved)
import Sudoku.Constraint (propagate)
import Solver.Backtrack (BacktrackProblem(..), solve)
import qualified Data.IntSet as IS
import qualified Data.Vector as V

-- | A move is: place value v at index i.
data SudokuMove = SudokuMove !Int !Int
  deriving (Show)

-- | Build the backtrack problem for Sudoku.
sudokuProblem :: BacktrackProblem Board SudokuMove
sudokuProblem = BacktrackProblem
  { isSolution = isSolved
  , candidates = mrvCandidates
  , applyMove  = applySudokuMove
  }

-- | MRV heuristic: pick the unfixed cell with fewest possibilities,
--   return moves for each possible value.
mrvCandidates :: Board -> [SudokuMove]
mrvCandidates (Board v) =
  case bestCell of
    Nothing       -> []
    Just (i, ps)  -> [SudokuMove i val | val <- IS.toList ps]
  where
    bestCell = V.ifoldl' pick Nothing v
    pick acc i (Possible ps) =
      case acc of
        Nothing -> Just (i, ps)
        Just (_, bestPs)
          | IS.size ps < IS.size bestPs -> Just (i, ps)
          | otherwise -> acc
    pick acc _ _ = acc

-- | Apply a move: fix the cell, then propagate constraints.
applySudokuMove :: SudokuMove -> Board -> Maybe Board
applySudokuMove (SudokuMove idx val) (Board v) =
  let v' = v V.// [(idx, Fixed val)]
  in  propagate (Board v')

-- | Solve a sudoku puzzle. First propagate, then backtrack if needed.
solveSudoku :: Board -> Maybe Board
solveSudoku board = do
  propagated <- propagate board
  if isSolved propagated
    then Just propagated
    else solve sudokuProblem propagated
