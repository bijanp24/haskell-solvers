module Chess.Search
  ( searchBestMove
  , SearchResult(..)
  ) where

import Chess.Types
import Chess.Board (makeMove, inCheck)
import Chess.MoveGen (generateLegalMoves)
import Chess.Eval (evaluate)
import Data.List (sortBy)
import Data.Ord (Down(..))
import Data.Array ((!))

data SearchResult = SearchResult
  { bestMove  :: !(Maybe Move)
  , bestScore :: !Int
  , nodesSearched :: !Int
  } deriving (Show)

mateScore :: Int
mateScore = 100000

maxQuiesceDepth :: Int
maxQuiesceDepth = 8

-- | Iterative deepening search up to a given depth.
searchBestMove :: Int -> GameState -> SearchResult
searchBestMove maxDepth gs =
  let results = [searchRoot d gs | d <- [1..maxDepth]]
  in  last results

-- | Search at root: try all moves, return best.
searchRoot :: Int -> GameState -> SearchResult
searchRoot depth gs =
  let moves = orderMoves gs (generateLegalMoves gs)
  in  case moves of
        [] -> SearchResult Nothing (if inCheck (gsToMove gs) gs then -mateScore else 0) 1
        _  -> go moves Nothing (-mateScore - 1) (-mateScore - 1) (mateScore + 1) 0
  where
    go [] bestMv bestSc _ _ nodes = SearchResult bestMv bestSc nodes
    go (m:ms) bestMv bestSc alpha beta nodes =
      let gs' = makeMove m gs
          SearchResult _ score n = negamax (depth - 1) (-beta) (-alpha) gs'
          score' = -score
          nodes' = nodes + n
      in  if score' >= beta
          then SearchResult (Just m) score' nodes'  -- Beta cutoff
          else if score' > alpha
               then go ms (Just m) score' score' beta nodes'
               else go ms bestMv bestSc alpha beta nodes'

-- | Negamax alpha-beta search.
negamax :: Int -> Int -> Int -> GameState -> SearchResult
negamax depth alpha beta gs
  | depth <= 0 = quiesce maxQuiesceDepth alpha beta gs
  | otherwise =
      let moves = orderMoves gs (generateLegalMoves gs)
      in  case moves of
            [] -> -- No legal moves: checkmate or stalemate
              let score = if inCheck (gsToMove gs) gs
                          then -(mateScore + depth)  -- Prefer faster mate
                          else 0
              in  SearchResult Nothing score 1
            _  -> searchMoves moves alpha beta 0

  where
    searchMoves [] a _ nodes = SearchResult Nothing a nodes
    searchMoves (m:ms) a b nodes =
      let gs' = makeMove m gs
          SearchResult _ score n = negamax (depth - 1) (-b) (-a) gs'
          score' = -score
          nodes' = nodes + n
      in  if score' >= b
          then SearchResult (Just m) score' nodes'  -- Beta cutoff
          else let a' = max a score'
               in  searchMoves ms a' b nodes'

-- | Quiescence search: only search captures at leaf nodes.
quiesce :: Int -> Int -> Int -> GameState -> SearchResult
quiesce depth alpha beta gs =
  let standPat = evaluate gs
  in  if depth <= 0
      then SearchResult Nothing standPat 1
      else if standPat >= beta
           then SearchResult Nothing standPat 1
           else let alpha' = max alpha standPat
                    captures = orderMoves gs $ filter isCapture (generateLegalMoves gs)
                in  searchCaptures captures alpha' beta 1
  where
    isCapture m =
      let brd = gsBoard gs
      in  case brd ! moveTo m of
            Just _  -> True
            Nothing -> moveType m == EnPassant

    searchCaptures [] a _ nodes = SearchResult Nothing a nodes
    searchCaptures (m:ms) a b nodes =
      let gs' = makeMove m gs
          SearchResult _ score n = quiesce (depth - 1) (-b) (-a) gs'
          score' = -score
          nodes' = nodes + n
      in  if score' >= b
          then SearchResult (Just m) score' nodes'
          else let a' = max a score'
               in  searchCaptures ms a' b nodes'

-- | Move ordering: captures first (MVV-LVA), then non-captures.
orderMoves :: GameState -> [Move] -> [Move]
orderMoves gs moves =
  let brd = gsBoard gs
      scored = map (\m -> (moveScore brd m, m)) moves
      sorted = sortBy (\(s1,_) (s2,_) -> compare (Down s1) (Down s2)) scored
  in  map snd sorted

moveScore :: Board -> Move -> Int
moveScore brd m = case brd ! moveTo m of
  Just (Piece _ victim) ->
    -- MVV-LVA: prioritize capturing valuable pieces with less valuable pieces
    pieceValue victim * 10 - attackerValue
  Nothing ->
    case moveType m of
      Promotion Queen -> 800
      Promotion _     -> 200
      _               -> 0
  where
    attackerValue = case brd ! moveFrom m of
      Just (Piece _ pt) -> pieceValue pt
      Nothing           -> 0
