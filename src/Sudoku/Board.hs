module Sudoku.Board
  ( mkBoard
  , rowGroup
  , colGroup
  , boxGroup
  , allGroups
  , peerIndices
  , prettyBoard
  , isSolved
  , isValid
  ) where

import Sudoku.Types
import qualified Data.IntSet as IS
import qualified Data.Vector as V
import Data.List (intercalate)
import Solver.Util (chunksOf)

-- | Build a board from a list of Maybe Int (Nothing = empty cell).
mkBoard :: [Maybe Int] -> Board
mkBoard vals
  | length vals /= 81 = error "mkBoard: expected 81 cells"
  | otherwise = Board $ V.fromList (map toCell vals)
  where
    toCell Nothing  = Possible allValues
    toCell (Just n) = Fixed n

-- | Indices for row r.
rowGroup :: Int -> [Int]
rowGroup r = [cellIndex r c | c <- [0..8]]

-- | Indices for column c.
colGroup :: Int -> [Int]
colGroup c = [cellIndex r c | r <- [0..8]]

-- | Indices for 3×3 box containing (br, bc) as top-left block coords.
boxGroup :: Int -> Int -> [Int]
boxGroup br bc =
  [cellIndex (br * 3 + dr) (bc * 3 + dc) | dr <- [0..2], dc <- [0..2]]

-- | All 27 groups (9 rows + 9 cols + 9 boxes).
allGroups :: [[Int]]
allGroups = rows ++ cols ++ boxes
  where
    rows  = [rowGroup r | r <- [0..8]]
    cols  = [colGroup c | c <- [0..8]]
    boxes = [boxGroup br bc | br <- [0..2], bc <- [0..2]]

-- | Peer indices for each cell (precomputed).
peerIndices :: V.Vector IS.IntSet
peerIndices = V.generate 81 $ \i ->
  let r = i `div` 9
      c = i `mod` 9
      br = r `div` 3
      bc = c `div` 3
      row = IS.fromList (rowGroup r)
      col = IS.fromList (colGroup c)
      box = IS.fromList (boxGroup br bc)
  in  IS.delete i (IS.unions [row, col, box])

-- | Pretty-print a board.
prettyBoard :: Board -> String
prettyBoard (Board v) =
  let cellStrs = map showCell (V.toList v)
      rows = chunksOf 9 cellStrs
      rowLines = map formatRow rows
      grouped = chunksOf 3 rowLines
      separator = "------+-------+------"
  in  intercalate ("\n" ++ separator ++ "\n") (map (intercalate "\n") grouped)
  where
    showCell (Fixed n)  = show n
    showCell (Possible _) = "."
    formatRow row =
      let groups = chunksOf 3 row
      in  intercalate " | " (map unwords groups)

-- | Check if board is fully solved (all cells fixed).
isSolved :: Board -> Bool
isSolved (Board v) = V.all isFixed v
  where
    isFixed (Fixed _) = True
    isFixed _         = False

-- | Check if a solved board is valid (all groups contain {1..9}).
isValid :: Board -> Bool
isValid board@(Board v) =
  isSolved board && all groupValid allGroups
  where
    groupValid grp =
      let vals = IS.fromList [n | i <- grp, Fixed n <- [v V.! i]]
      in  vals == allValues
