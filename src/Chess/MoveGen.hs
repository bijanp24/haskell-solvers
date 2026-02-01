module Chess.MoveGen
  ( generateMoves
  , generateLegalMoves
  , perft
  ) where

import Chess.Types
import Chess.Board (makeMove, inCheck, isAttackedBy)
import Data.Array ((!), assocs)

-- | Generate all legal moves for the side to move.
generateLegalMoves :: GameState -> [Move]
generateLegalMoves gs =
  let side = gsToMove gs
      pseudoLegal = generateMoves gs
  in  filter (\m -> not (inCheck side (makeMove m gs))) pseudoLegal

-- | Generate all pseudo-legal moves (may leave own king in check).
generateMoves :: GameState -> [Move]
generateMoves gs =
  let side = gsToMove gs
      brd  = gsBoard gs
      pieces = [(sq, p) | (sq, Just p@(Piece c _)) <- assocs brd, c == side]
  in  concatMap (\(sq, p) -> generatePieceMoves gs sq p) pieces
   ++ generateCastleMoves gs

generatePieceMoves :: GameState -> Square -> Piece -> [Move]
generatePieceMoves gs from (Piece color pt) = case pt of
  Pawn   -> generatePawnMoves gs from color
  Knight -> generateKnightMoves gs from color
  Bishop -> generateSliderMoves gs from color [(-1,-1),(-1,1),(1,-1),(1,1)]
  Rook   -> generateSliderMoves gs from color [(-1,0),(1,0),(0,-1),(0,1)]
  Queen  -> generateSliderMoves gs from color
              [(-1,-1),(-1,1),(1,-1),(1,1),(-1,0),(1,0),(0,-1),(0,1)]
  King   -> generateKingMoves gs from color

generatePawnMoves :: GameState -> Square -> Color -> [Move]
generatePawnMoves gs (r, f) color =
  let dir = if color == White then 1 else -1
      startRank = if color == White then 1 else 6
      promoRank = if color == White then 7 else 0
      brd = gsBoard gs
      -- Single push
      pushSq = (r + dir, f)
      pushMoves
        | isOnBoard pushSq && brd ! pushSq == Nothing =
            if fst pushSq == promoRank
            then [Move (r,f) pushSq (Promotion pt) | pt <- [Queen, Rook, Bishop, Knight]]
            else [Move (r,f) pushSq Normal]
        | otherwise = []
      -- Double push
      dblSq = (r + 2 * dir, f)
      dblMoves
        | r == startRank
        , isOnBoard pushSq && brd ! pushSq == Nothing
        , isOnBoard dblSq  && brd ! dblSq  == Nothing
        = [Move (r,f) dblSq DoublePawnPush]
        | otherwise = []
      -- Captures
      captureSqs = [(r + dir, f - 1), (r + dir, f + 1)]
      captureMoves = concatMap (\to ->
        if isOnBoard to
        then case brd ! to of
               Just (Piece c _) | c /= color ->
                 if fst to == promoRank
                 then [Move (r,f) to (Promotion pt) | pt <- [Queen, Rook, Bishop, Knight]]
                 else [Move (r,f) to Normal]
               _ -> []
        else []) captureSqs
      -- En passant
      epMoves = case gsEnPassant gs of
        Just epSq
          | epSq `elem` captureSqs -> [Move (r,f) epSq EnPassant]
        _ -> []
  in  pushMoves ++ dblMoves ++ captureMoves ++ epMoves

generateKnightMoves :: GameState -> Square -> Color -> [Move]
generateKnightMoves gs (r, f) color =
  let brd = gsBoard gs
      offsets = [(-2,-1),(-2,1),(-1,-2),(-1,2),(1,-2),(1,2),(2,-1),(2,1)]
      targets = [(r+dr, f+df) | (dr,df) <- offsets]
  in  [Move (r,f) to Normal | to <- targets
      , isOnBoard to
      , case brd ! to of
          Nothing         -> True
          Just (Piece c _) -> c /= color
      ]

generateSliderMoves :: GameState -> Square -> Color -> [(Int,Int)] -> [Move]
generateSliderMoves gs (r, f) color dirs =
  concatMap (slideDir (gsBoard gs) (r,f) color) dirs

slideDir :: Board -> Square -> Color -> (Int, Int) -> [Move]
slideDir brd from color (dr, df) = go (fst from + dr) (snd from + df)
  where
    go r' f'
      | not (isOnBoard (r', f')) = []
      | otherwise = case brd ! (r', f') of
          Nothing         -> Move from (r', f') Normal : go (r' + dr) (f' + df)
          Just (Piece c _)
            | c /= color  -> [Move from (r', f') Normal]
            | otherwise   -> []

generateKingMoves :: GameState -> Square -> Color -> [Move]
generateKingMoves gs (r, f) color =
  let brd = gsBoard gs
      offsets = [(-1,-1),(-1,0),(-1,1),(0,-1),(0,1),(1,-1),(1,0),(1,1)]
      targets = [(r+dr, f+df) | (dr,df) <- offsets]
  in  [Move (r,f) to Normal | to <- targets
      , isOnBoard to
      , case brd ! to of
          Nothing         -> True
          Just (Piece c _) -> c /= color
      ]

generateCastleMoves :: GameState -> [Move]
generateCastleMoves gs =
  let side = gsToMove gs
      brd  = gsBoard gs
      cr   = gsCastle gs
      rank = if side == White then 0 else 7
      kingSq = (rank, 4)
  in  -- King-side castling
      [ Move kingSq (rank, 6) CastleKingSide
      | canCastleKS side cr
      , brd ! (rank, 5) == Nothing
      , brd ! (rank, 6) == Nothing
      , not (isAttackedBy (oppositeColor side) (rank, 4) gs)
      , not (isAttackedBy (oppositeColor side) (rank, 5) gs)
      , not (isAttackedBy (oppositeColor side) (rank, 6) gs)
      ]
   ++ -- Queen-side castling
      [ Move kingSq (rank, 2) CastleQueenSide
      | canCastleQS side cr
      , brd ! (rank, 1) == Nothing
      , brd ! (rank, 2) == Nothing
      , brd ! (rank, 3) == Nothing
      , not (isAttackedBy (oppositeColor side) (rank, 4) gs)
      , not (isAttackedBy (oppositeColor side) (rank, 3) gs)
      , not (isAttackedBy (oppositeColor side) (rank, 2) gs)
      ]
  where
    canCastleKS White = whiteKingSide
    canCastleKS Black = blackKingSide
    canCastleQS White = whiteQueenSide
    canCastleQS Black = blackQueenSide

-- | Perft: count leaf nodes at a given depth (for move generation verification).
perft :: Int -> GameState -> Int
perft 0 _  = 1
perft d gs =
  let moves = generateLegalMoves gs
  in  sum [perft (d - 1) (makeMove m gs) | m <- moves]
