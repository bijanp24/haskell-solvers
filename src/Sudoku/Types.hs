module Sudoku.Types
  ( Cell(..)
  , Board(..)
  , boardSize
  , allValues
  , cellIndex
  , possibleCount
  ) where

import qualified Data.IntSet as IS
import qualified Data.Vector as V
import Control.DeepSeq (NFData(..))

boardSize :: Int
boardSize = 9

allValues :: IS.IntSet
allValues = IS.fromList [1..9]

data Cell
  = Fixed  {-# UNPACK #-} !Int
  | Possible !IS.IntSet
  deriving (Show, Eq)

instance NFData Cell where
  rnf (Fixed n)    = rnf n
  rnf (Possible s) = rnf s

newtype Board = Board { cells :: V.Vector Cell }
  deriving (Show, Eq)

instance NFData Board where
  rnf (Board v) = rnf v

cellIndex :: Int -> Int -> Int
cellIndex r c = r * boardSize + c

possibleCount :: Cell -> Int
possibleCount (Fixed _)    = 0
possibleCount (Possible s) = IS.size s
