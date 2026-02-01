module Solver.Backtrack
  ( BacktrackProblem(..)
  , solve
  , solveAll
  ) where

-- | Generic depth-first backtracking combinator.
data BacktrackProblem s a = BacktrackProblem
  { isSolution :: s -> Bool
  , candidates :: s -> [a]
  , applyMove  :: a -> s -> Maybe s
  }

-- | Find first solution via depth-first search.
solve :: BacktrackProblem s a -> s -> Maybe s
solve prob = go
  where
    go st
      | isSolution prob st = Just st
      | otherwise = tryMoves (candidates prob st)
      where
        tryMoves []     = Nothing
        tryMoves (m:ms) = case applyMove prob m st of
          Nothing  -> tryMoves ms
          Just st' -> case go st' of
            Nothing  -> tryMoves ms
            Just sol -> Just sol

-- | Find all solutions (lazy).
solveAll :: BacktrackProblem s a -> s -> [s]
solveAll prob = go
  where
    go st
      | isSolution prob st = [st]
      | otherwise = concatMap tryMove (candidates prob st)
      where
        tryMove m = case applyMove prob m st of
          Nothing  -> []
          Just st' -> go st'
