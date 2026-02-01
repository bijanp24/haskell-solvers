module Chess.Types
  ( Color(..)
  , PieceType(..)
  , Piece(..)
  , Square
  , Board
  , CastleRights(..)
  , GameState(..)
  , Move(..)
  , MoveType(..)
  , oppositeColor
  , emptyBoard
  , startingCastleRights
  , isOnBoard
  , pieceValue
  ) where

import Data.Array (Array, listArray)
import Control.DeepSeq (NFData(..))

data Color = White | Black
  deriving (Show, Eq, Ord)

instance NFData Color where
  rnf White = ()
  rnf Black = ()

data PieceType = Pawn | Knight | Bishop | Rook | Queen | King
  deriving (Show, Eq, Ord, Enum, Bounded)

instance NFData PieceType where
  rnf !_ = ()

data Piece = Piece
  { pieceColor :: !Color
  , pieceType  :: !PieceType
  } deriving (Show, Eq, Ord)

instance NFData Piece where
  rnf (Piece c t) = rnf c `seq` rnf t

type Square = (Int, Int)  -- (rank 0-7, file 0-7), rank 0 = rank 1 (white's back rank)

type Board = Array Square (Maybe Piece)

data CastleRights = CastleRights
  { whiteKingSide  :: !Bool
  , whiteQueenSide :: !Bool
  , blackKingSide  :: !Bool
  , blackQueenSide :: !Bool
  } deriving (Show, Eq)

instance NFData CastleRights where
  rnf (CastleRights a b c d) = rnf a `seq` rnf b `seq` rnf c `seq` rnf d

data GameState = GameState
  { gsBoard       :: !Board
  , gsToMove      :: !Color
  , gsCastle      :: !CastleRights
  , gsEnPassant   :: !(Maybe Square)
  , gsHalfMove    :: !Int
  , gsFullMove    :: !Int
  } deriving (Show, Eq)

instance NFData GameState where
  rnf (GameState b tm c ep hm fm) =
    rnf b `seq` rnf tm `seq` rnf c `seq` rnf ep `seq` rnf hm `seq` rnf fm

data MoveType
  = Normal
  | DoublePawnPush
  | EnPassant
  | CastleKingSide
  | CastleQueenSide
  | Promotion !PieceType
  deriving (Show, Eq)

instance NFData MoveType where
  rnf Normal          = ()
  rnf DoublePawnPush  = ()
  rnf EnPassant       = ()
  rnf CastleKingSide  = ()
  rnf CastleQueenSide = ()
  rnf (Promotion t)   = rnf t

data Move = Move
  { moveFrom :: !Square
  , moveTo   :: !Square
  , moveType :: !MoveType
  } deriving (Show, Eq)

instance NFData Move where
  rnf (Move f t mt) = rnf f `seq` rnf t `seq` rnf mt

oppositeColor :: Color -> Color
oppositeColor White = Black
oppositeColor Black = White

emptyBoard :: Board
emptyBoard = listArray ((0,0),(7,7)) (replicate 64 Nothing)

startingCastleRights :: CastleRights
startingCastleRights = CastleRights True True True True

isOnBoard :: Square -> Bool
isOnBoard (r, f) = r >= 0 && r <= 7 && f >= 0 && f <= 7

-- | Material value in centipawns
pieceValue :: PieceType -> Int
pieceValue Pawn   = 100
pieceValue Knight = 320
pieceValue Bishop = 330
pieceValue Rook   = 500
pieceValue Queen  = 900
pieceValue King   = 20000
