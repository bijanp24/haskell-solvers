module Main where

import Test.Tasty
import qualified Sudoku.SolverTest
import qualified Chess.FENTest
import qualified Chess.MoveGenTest

main :: IO ()
main = defaultMain $ testGroup "Haskell Solvers"
  [ Sudoku.SolverTest.tests
  , Chess.FENTest.tests
  , Chess.MoveGenTest.tests
  ]
