module Sudoku.Constraint
  ( eliminate
  , propagate
  , nakedSingles
  , hiddenSingles
  ) where

import Sudoku.Types
import Sudoku.Board
import qualified Data.IntSet as IS
import qualified Data.Vector as V

-- | Eliminate a value from a cell's possibilities.
--   If the cell is reduced to a single possibility, fix it and propagate
--   (eliminate the new fixed value from all its peers).
--   Returns Nothing on contradiction.
eliminate :: Int -> Int -> Board -> Maybe Board
eliminate idx val (Board v) =
  case v V.! idx of
    Fixed n
      | n == val  -> Nothing  -- Contradiction
      | otherwise -> Just (Board v)
    Possible ps ->
      let ps' = IS.delete val ps
      in  case IS.size ps' of
            0 -> Nothing  -- Contradiction: no possibilities left
            1 -> let n = IS.findMin ps'
                     v' = v V.// [(idx, Fixed n)]
                 in  eliminateFromPeers idx n (Board v')
            _ -> Just (Board (v V.// [(idx, Possible ps')]))

-- | Eliminate a value from all peers of a cell.
eliminateFromPeers :: Int -> Int -> Board -> Maybe Board
eliminateFromPeers idx val b =
  let peers = IS.toList (peerIndices V.! idx)
  in  foldlM (\b' p -> eliminate p val b') b peers

-- | Assign a value to a cell: eliminate all OTHER values from it.
--   This triggers cascading propagation via eliminate.
assign :: Int -> Int -> Board -> Maybe Board
assign idx val (Board v) =
  case v V.! idx of
    Fixed n -> if n == val then Just (Board v) else Nothing
    Possible ps ->
      let others = IS.delete val ps
      in  foldlM (\b' other -> eliminate idx other b') (Board v) (IS.toList others)

-- | Propagate fixed values: for each Fixed cell, eliminate its value from all peers.
--   Since eliminate now cascades, one pass suffices.
nakedSingles :: Board -> Maybe Board
nakedSingles board = foldlM go board [0..80]
  where
    go b i = case cells b V.! i of
      Fixed n -> eliminateFromPeers i n b
      _       -> Just b

-- | Hidden singles: if a value can only go in one place in a group, assign it there.
hiddenSingles :: Board -> Maybe Board
hiddenSingles board = foldlM go board allGroups
  where
    go b grp = foldlM (checkValue grp) b [1..9]

    checkValue grp b val =
      let possiblePlaces = [i | i <- grp, canHaveValue (cells b V.! i) val]
      in  case possiblePlaces of
            []  -> if any (\i -> isFixedTo (cells b V.! i) val) grp
                   then Just b
                   else Nothing
            [i] -> case cells b V.! i of
                     Fixed _  -> Just b
                     Possible _ -> assign i val b
            _   -> Just b

    canHaveValue (Fixed _)    _   = False
    canHaveValue (Possible ps) val = IS.member val ps

    isFixedTo (Fixed n) val = n == val
    isFixedTo _         _   = False

-- | Propagate constraints to fixpoint.
propagate :: Board -> Maybe Board
propagate board = do
  b1 <- nakedSingles board
  b2 <- hiddenSingles b1
  if cells b2 == cells board
    then Just board
    else propagate b2

-- Helpers
foldlM :: (a -> b -> Maybe a) -> a -> [b] -> Maybe a
foldlM _ acc []     = Just acc
foldlM f acc (x:xs) = case f acc x of
  Nothing  -> Nothing
  Just acc' -> foldlM f acc' xs
