module Solver.Util
  ( formatGrid
  , timeAction
  , chunksOf
  ) where

import Data.List (intercalate)
import System.CPUTime (getCPUTime)
import Text.Printf (printf)

-- | Format a list of strings as an N×N grid with separators.
formatGrid :: Int -> Int -> [String] -> String
formatGrid blockR blockC cells =
  let n = blockR * blockC
      rows = chunksOf n cells
      rowStrs = map formatRow rows
      grouped = chunksOf blockR rowStrs
      separator = intercalate "+" (replicate blockC (replicate (blockC * 2 + 1) '-'))
  in  intercalate ("\n" ++ separator ++ "\n") (map unlines grouped)
  where
    formatRow row =
      let groups = chunksOf blockC row
      in  intercalate " | " (map unwords groups)

-- | Time an IO action, print elapsed time, return result.
timeAction :: String -> IO a -> IO a
timeAction label action = do
  t0 <- getCPUTime
  result <- action
  t1 <- getCPUTime
  let elapsed = fromIntegral (t1 - t0) / (1e12 :: Double)
  printf "%s: %.4f seconds\n" label elapsed
  return result

-- | Split a list into chunks of size n.
chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b
