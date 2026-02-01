module Main where

import Sudoku.Parser (parseSudoku)
import Sudoku.Board (prettyBoard, isValid)
import Sudoku.Solver (solveSudoku)
import Sudoku.Examples
import Solver.Util (timeAction)
import System.IO (hFlush, stdout)

main :: IO ()
main = do
  putStrLn "=== Haskell Sudoku Solver ==="
  putStrLn ""

  solvePuzzle "Easy" easy1
  solvePuzzle "Medium" medium1
  solvePuzzle "Hard" hard1
  solvePuzzle "Arto Inkala" hardInkala
  solvePuzzle "Evil" evil1

  putStrLn ""
  putStrLn "Enter a puzzle string (81 chars, '.' for empty), or 'quit':"
  interactiveLoop

solvePuzzle :: String -> String -> IO ()
solvePuzzle name puzzleStr = do
  putStrLn $ "--- " ++ name ++ " ---"
  let board = parseSudoku puzzleStr
  putStrLn "Input:"
  putStrLn (prettyBoard board)
  putStrLn ""
  result <- timeAction ("Solve " ++ name) $ do
    let sol = solveSudoku board
    case sol of
      Nothing -> do
        putStrLn "No solution found!"
        return Nothing
      Just solved -> do
        putStrLn "Solution:"
        putStrLn (prettyBoard solved)
        putStrLn $ "Valid: " ++ show (isValid solved)
        return (Just solved)
  case result of
    Nothing -> return ()
    Just _  -> return ()
  putStrLn ""

interactiveLoop :: IO ()
interactiveLoop = do
  putStr "> "
  hFlush stdout
  input <- getLine
  case input of
    "quit" -> putStrLn "Bye!"
    _      -> do
      solvePuzzle "Interactive" input
      interactiveLoop
