module Chess.Board
  ( makeMove
  , prettyBoard
  , inCheck
  , isAttackedBy
  , findKing
  , squareToAlg
  , algToSquare
  ) where

import Chess.Types
import Data.Array ((!), (//), assocs)
import Data.Maybe (isJust)

-- | Make a move on the game state. Does NOT validate legality.
makeMove :: Move -> GameState -> GameState
makeMove mv gs =
  let brd  = gsBoard gs
      from = moveFrom mv
      to   = moveTo mv
      piece = brd ! from
      captured = brd ! to
      side = gsToMove gs
      -- Base board update: clear from, place piece at to
      brd1 = brd // [(from, Nothing), (to, piece)]
      -- Handle special move types
      brd2 = case moveType mv of
        EnPassant ->
          let capturedPawnRank = fst from
          in  brd1 // [((capturedPawnRank, snd to), Nothing)]
        CastleKingSide ->
          let r = fst from
          in  brd1 // [((r, 7), Nothing), ((r, 5), Just (Piece side Rook))]
        CastleQueenSide ->
          let r = fst from
          in  brd1 // [((r, 0), Nothing), ((r, 3), Just (Piece side Rook))]
        Promotion pt ->
          brd1 // [(to, Just (Piece side pt))]
        _ -> brd1
      -- En passant square
      newEP = case moveType mv of
        DoublePawnPush ->
          let epRank = (fst from + fst to) `div` 2
          in  Just (epRank, snd from)
        _ -> Nothing
      -- Update castling rights
      castle' = updateCastle from to (gsCastle gs)
      -- Half-move clock
      isPawnMove = case piece of
        Just (Piece _ Pawn) -> True
        _                   -> False
      isCapture = isJust captured || moveType mv == EnPassant
      halfMove' = if isPawnMove || isCapture then 0 else gsHalfMove gs + 1
      -- Full move counter
      fullMove' = if side == Black then gsFullMove gs + 1 else gsFullMove gs
  in  GameState
    { gsBoard     = brd2
    , gsToMove    = oppositeColor side
    , gsCastle    = castle'
    , gsEnPassant = newEP
    , gsHalfMove  = halfMove'
    , gsFullMove  = fullMove'
    }

-- | Update castling rights based on piece movement.
updateCastle :: Square -> Square -> CastleRights -> CastleRights
updateCastle from to cr = cr
  { whiteKingSide  = whiteKingSide cr  && from /= (0,4) && from /= (0,7) && to /= (0,7)
  , whiteQueenSide = whiteQueenSide cr && from /= (0,4) && from /= (0,0) && to /= (0,0)
  , blackKingSide  = blackKingSide cr  && from /= (7,4) && from /= (7,7) && to /= (7,7)
  , blackQueenSide = blackQueenSide cr && from /= (7,4) && from /= (7,0) && to /= (7,0)
  }

-- | Pretty-print the board.
prettyBoard :: GameState -> String
prettyBoard gs = unlines $
  [rankLine r | r <- [7,6..0]] ++
  ["  a b c d e f g h", "", info]
  where
    brd = gsBoard gs
    rankLine r =
      show (r + 1) ++ " " ++ unwords [showSquare (brd ! (r, f)) | f <- [0..7]]
    showSquare Nothing  = "."
    showSquare (Just p) = [pieceUnicode p]
    info = (if gsToMove gs == White then "White" else "Black") ++ " to move"

pieceUnicode :: Piece -> Char
pieceUnicode (Piece White Pawn)   = 'P'
pieceUnicode (Piece White Knight) = 'N'
pieceUnicode (Piece White Bishop) = 'B'
pieceUnicode (Piece White Rook)   = 'R'
pieceUnicode (Piece White Queen)  = 'Q'
pieceUnicode (Piece White King)   = 'K'
pieceUnicode (Piece Black Pawn)   = 'p'
pieceUnicode (Piece Black Knight) = 'n'
pieceUnicode (Piece Black Bishop) = 'b'
pieceUnicode (Piece Black Rook)   = 'r'
pieceUnicode (Piece Black Queen)  = 'q'
pieceUnicode (Piece Black King)   = 'k'

-- | Is the given color's king in check?
inCheck :: Color -> GameState -> Bool
inCheck color gs =
  case findKing color (gsBoard gs) of
    Nothing  -> False  -- Should not happen in valid game
    Just sq  -> isAttackedBy (oppositeColor color) sq gs

-- | Find the king of the given color.
findKing :: Color -> Board -> Maybe Square
findKing color brd =
  case [sq | (sq, Just (Piece c King)) <- assocs brd, c == color] of
    (sq:_) -> Just sq
    []     -> Nothing

-- | Is a square attacked by any piece of the given color?
isAttackedBy :: Color -> Square -> GameState -> Bool
isAttackedBy attackColor sq gs =
  let brd = gsBoard gs
  in  attackedByPawn attackColor sq brd
   || attackedByKnight attackColor sq brd
   || attackedByKing attackColor sq brd
   || attackedBySlider attackColor sq brd

attackedByPawn :: Color -> Square -> Board -> Bool
attackedByPawn color (r, f) brd =
  let dir = if color == White then -1 else 1  -- Pawns of 'color' attack from their perspective
      attackSquares = [(r + dir, f - 1), (r + dir, f + 1)]
  in  any (\sq -> isOnBoard sq && brd ! sq == Just (Piece color Pawn)) attackSquares

attackedByKnight :: Color -> Square -> Board -> Bool
attackedByKnight color (r, f) brd =
  let offsets = [(-2,-1),(-2,1),(-1,-2),(-1,2),(1,-2),(1,2),(2,-1),(2,1)]
      squares = [(r+dr, f+df) | (dr,df) <- offsets]
  in  any (\sq -> isOnBoard sq && brd ! sq == Just (Piece color Knight)) squares

attackedByKing :: Color -> Square -> Board -> Bool
attackedByKing color (r, f) brd =
  let offsets = [(-1,-1),(-1,0),(-1,1),(0,-1),(0,1),(1,-1),(1,0),(1,1)]
      squares = [(r+dr, f+df) | (dr,df) <- offsets]
  in  any (\sq -> isOnBoard sq && brd ! sq == Just (Piece color King)) squares

attackedBySlider :: Color -> Square -> Board -> Bool
attackedBySlider color sq brd =
  let diagonals   = [(-1,-1),(-1,1),(1,-1),(1,1)]
      straights   = [(-1,0),(1,0),(0,-1),(0,1)]
      diagAttack   = any (slideAttack color sq brd [Bishop, Queen]) diagonals
      straightAttack = any (slideAttack color sq brd [Rook, Queen]) straights
  in  diagAttack || straightAttack

slideAttack :: Color -> Square -> Board -> [PieceType] -> (Int, Int) -> Bool
slideAttack color (r, f) brd validTypes (dr, df) = go (r + dr) (f + df)
  where
    go r' f'
      | not (isOnBoard (r', f')) = False
      | otherwise = case brd ! (r', f') of
          Nothing -> go (r' + dr) (f' + df)
          Just (Piece c pt) ->
            c == color && pt `elem` validTypes

-- | Convert a square to algebraic notation (e.g., (0,0) -> "a1").
squareToAlg :: Square -> String
squareToAlg (r, f) = [toEnum (fromEnum 'a' + f), toEnum (fromEnum '1' + r)]

-- | Parse algebraic notation to a square (e.g., "e2" -> Just (1,4)).
algToSquare :: String -> Maybe Square
algToSquare [file, rank] =
  let f = fromEnum file - fromEnum 'a'
      r = fromEnum rank - fromEnum '1'
  in  if f >= 0 && f <= 7 && r >= 0 && r <= 7
      then Just (r, f)
      else Nothing
algToSquare _ = Nothing
