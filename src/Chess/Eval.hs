module Chess.Eval
  ( evaluate
  , materialScore
  ) where

import Chess.Types
import Data.Array (assocs)

-- | Evaluate position from the perspective of the side to move (centipawns).
evaluate :: GameState -> Int
evaluate gs =
  let raw = evaluateRaw gs
  in  case gsToMove gs of
        White -> raw
        Black -> -raw

-- | Evaluate position from White's perspective.
evaluateRaw :: GameState -> Int
evaluateRaw gs =
  let brd = gsBoard gs
      scores = [evalPiece sq p | (sq, Just p) <- assocs brd]
  in  sum scores

evalPiece :: Square -> Piece -> Int
evalPiece sq (Piece White pt) =   pieceValue pt + pst pt White sq
evalPiece sq (Piece Black pt) = -(pieceValue pt + pst pt Black sq)

-- | Material score only (for debugging/display).
materialScore :: GameState -> Int
materialScore gs =
  let brd = gsBoard gs
  in  sum [sign c * pieceValue pt | (_, Just (Piece c pt)) <- assocs brd]
  where
    sign White = 1
    sign Black = -1

-- | Piece-square table lookup. Tables are from White's perspective;
--   for Black, we mirror the rank.
pst :: PieceType -> Color -> Square -> Int
pst pt color (r, f) =
  let r' = case color of White -> r; Black -> 7 - r
      idx = r' * 8 + f
      table = pstTable pt
  in  table !! idx

pstTable :: PieceType -> [Int]
pstTable Pawn = pstPawn
pstTable Knight = pstKnight
pstTable Bishop = pstBishop
pstTable Rook = pstRook
pstTable Queen = pstQueen
pstTable King = pstKing

-- Piece-square tables (from rank 1 to rank 8, file a to h, White's perspective)
pstPawn :: [Int]
pstPawn =
  [  0,  0,  0,  0,  0,  0,  0,  0
  ,  5, 10, 10,-20,-20, 10, 10,  5
  ,  5, -5,-10,  0,  0,-10, -5,  5
  ,  0,  0,  0, 20, 20,  0,  0,  0
  ,  5,  5, 10, 25, 25, 10,  5,  5
  , 10, 10, 20, 30, 30, 20, 10, 10
  , 50, 50, 50, 50, 50, 50, 50, 50
  ,  0,  0,  0,  0,  0,  0,  0,  0
  ]

pstKnight :: [Int]
pstKnight =
  [-50,-40,-30,-30,-30,-30,-40,-50
  ,-40,-20,  0,  5,  5,  0,-20,-40
  ,-30,  0, 10, 15, 15, 10,  0,-30
  ,-30,  5, 15, 20, 20, 15,  5,-30
  ,-30,  0, 15, 20, 20, 15,  0,-30
  ,-30,  5, 10, 15, 15, 10,  5,-30
  ,-40,-20,  0,  0,  0,  0,-20,-40
  ,-50,-40,-30,-30,-30,-30,-40,-50
  ]

pstBishop :: [Int]
pstBishop =
  [-20,-10,-10,-10,-10,-10,-10,-20
  ,-10,  5,  0,  0,  0,  0,  5,-10
  ,-10, 10, 10, 10, 10, 10, 10,-10
  ,-10,  0, 10, 10, 10, 10,  0,-10
  ,-10,  5,  5, 10, 10,  5,  5,-10
  ,-10,  0,  5, 10, 10,  5,  0,-10
  ,-10,  0,  0,  0,  0,  0,  0,-10
  ,-20,-10,-10,-10,-10,-10,-10,-20
  ]

pstRook :: [Int]
pstRook =
  [  0,  0,  0,  5,  5,  0,  0,  0
  , -5,  0,  0,  0,  0,  0,  0, -5
  , -5,  0,  0,  0,  0,  0,  0, -5
  , -5,  0,  0,  0,  0,  0,  0, -5
  , -5,  0,  0,  0,  0,  0,  0, -5
  , -5,  0,  0,  0,  0,  0,  0, -5
  ,  5, 10, 10, 10, 10, 10, 10,  5
  ,  0,  0,  0,  0,  0,  0,  0,  0
  ]

pstQueen :: [Int]
pstQueen =
  [-20,-10,-10, -5, -5,-10,-10,-20
  ,-10,  0,  5,  0,  0,  0,  0,-10
  ,-10,  5,  5,  5,  5,  5,  0,-10
  ,  0,  0,  5,  5,  5,  5,  0, -5
  , -5,  0,  5,  5,  5,  5,  0, -5
  ,-10,  0,  5,  5,  5,  5,  0,-10
  ,-10,  0,  0,  0,  0,  0,  0,-10
  ,-20,-10,-10, -5, -5,-10,-10,-20
  ]

pstKing :: [Int]
pstKing =
  [ 20, 30, 10,  0,  0, 10, 30, 20
  , 20, 20,  0,  0,  0,  0, 20, 20
  ,-10,-20,-20,-20,-20,-20,-20,-10
  ,-20,-30,-30,-40,-40,-30,-30,-20
  ,-30,-40,-40,-50,-50,-40,-40,-30
  ,-30,-40,-40,-50,-50,-40,-40,-30
  ,-30,-40,-40,-50,-50,-40,-40,-30
  ,-30,-40,-40,-50,-50,-40,-40,-30
  ]
