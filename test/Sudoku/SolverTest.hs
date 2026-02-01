module Sudoku.SolverTest (tests) where

import Test.Tasty
import Test.Tasty.HUnit
import Sudoku.Parser (parseSudoku)
import Sudoku.Board (isValid, isSolved)
import Sudoku.Solver (solveSudoku)
import Sudoku.Examples

tests :: TestTree
tests = testGroup "Sudoku Solver"
  [ testCase "Easy puzzle is solvable and valid" $ do
      let board = parseSudoku easy1
      case solveSudoku board of
        Nothing -> assertFailure "Failed to solve easy puzzle"
        Just solved -> do
          assertBool "Solution should be complete" (isSolved solved)
          assertBool "Solution should be valid" (isValid solved)

  , testCase "Medium puzzle is solvable and valid" $ do
      let board = parseSudoku medium1
      case solveSudoku board of
        Nothing -> assertFailure "Failed to solve medium puzzle"
        Just solved -> do
          assertBool "Solution should be complete" (isSolved solved)
          assertBool "Solution should be valid" (isValid solved)

  , testCase "Hard puzzle is solvable and valid" $ do
      let board = parseSudoku hard1
      case solveSudoku board of
        Nothing -> assertFailure "Failed to solve hard puzzle"
        Just solved -> do
          assertBool "Solution should be complete" (isSolved solved)
          assertBool "Solution should be valid" (isValid solved)

  , testCase "Arto Inkala puzzle is solvable and valid" $ do
      let board = parseSudoku hardInkala
      case solveSudoku board of
        Nothing -> assertFailure "Failed to solve Inkala puzzle"
        Just solved -> do
          assertBool "Solution should be complete" (isSolved solved)
          assertBool "Solution should be valid" (isValid solved)

  , testCase "Evil puzzle is solvable and valid" $ do
      let board = parseSudoku evil1
      case solveSudoku board of
        Nothing -> assertFailure "Failed to solve evil puzzle"
        Just solved -> do
          assertBool "Solution should be complete" (isSolved solved)
          assertBool "Solution should be valid" (isValid solved)

  , testCase "Invalid puzzle returns Nothing" $ do
      -- Two 1s in the same row
      let badPuzzle = "11......................................................" ++ replicate 25 '.'
      let board = parseSudoku badPuzzle
      case solveSudoku board of
        Nothing -> return ()  -- Expected
        Just _  -> assertFailure "Should not solve invalid puzzle"
  ]
