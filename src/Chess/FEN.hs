module Chess.FEN
  ( parseFEN
  , toFEN
  , startingFEN
  ) where

import Chess.Types
import Data.Array (listArray, (!))
import Data.Char (isDigit, digitToInt, toLower)
import Data.List (intercalate)

startingFEN :: String
startingFEN = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

parseFEN :: String -> GameState
parseFEN fen =
  case words fen of
    [pos, clr, castling, ep, halfM, fullM] ->
      GameState
        { gsBoard     = parseBoard pos
        , gsToMove    = parseColor clr
        , gsCastle    = parseCastle castling
        , gsEnPassant = parseEP ep
        , gsHalfMove  = read halfM
        , gsFullMove  = read fullM
        }
    _ -> error $ "parseFEN: invalid FEN string: " ++ fen

parseBoard :: String -> Board
parseBoard s =
  let ranks = splitOn '/' s
  in  if length ranks /= 8
      then error "parseFEN: expected 8 ranks"
      else let cells = concatMap parseRank (reverse ranks)
           in  if length cells /= 64
               then error "parseFEN: expected 64 squares"
               else listArray ((0,0),(7,7))
                    [cells !! (r * 8 + f) | r <- [0..7], f <- [0..7]]
  where
    parseRank [] = []
    parseRank (c:cs)
      | isDigit c = replicate (digitToInt c) Nothing ++ parseRank cs
      | otherwise = Just (charToPiece c) : parseRank cs

parseColor :: String -> Color
parseColor "w" = White
parseColor "b" = Black
parseColor s   = error $ "parseFEN: invalid color: " ++ s

parseCastle :: String -> CastleRights
parseCastle "-" = CastleRights False False False False
parseCastle s   = CastleRights
  { whiteKingSide  = 'K' `elem` s
  , whiteQueenSide = 'Q' `elem` s
  , blackKingSide  = 'k' `elem` s
  , blackQueenSide = 'q' `elem` s
  }

parseEP :: String -> Maybe Square
parseEP "-" = Nothing
parseEP [file, rank] =
  let f = fromEnum file - fromEnum 'a'
      r = fromEnum rank - fromEnum '1'
  in  if f >= 0 && f <= 7 && r >= 0 && r <= 7
      then Just (r, f)
      else Nothing
parseEP _ = Nothing

toFEN :: GameState -> String
toFEN gs = unwords
  [ boardToFEN (gsBoard gs)
  , colorToFEN (gsToMove gs)
  , castleToFEN (gsCastle gs)
  , epToFEN (gsEnPassant gs)
  , show (gsHalfMove gs)
  , show (gsFullMove gs)
  ]

boardToFEN :: Board -> String
boardToFEN brd =
  let ranks = [ [brd ! (r, f) | f <- [0..7]] | r <- [7,6..0] ]
  in  intercalate "/" (map rankToFEN ranks)
  where
    rankToFEN [] = ""
    rankToFEN cells =
      let (empties, rest) = span (== Nothing) cells
      in  if null empties
          then case cells of
                 (Just p : cs) -> pieceToChar p : rankToFEN cs
                 _             -> ""
          else show (length empties) ++ rankToFEN rest

colorToFEN :: Color -> String
colorToFEN White = "w"
colorToFEN Black = "b"

castleToFEN :: CastleRights -> String
castleToFEN (CastleRights wk wq bk bq) =
  let s = concat [ if wk then "K" else ""
                 , if wq then "Q" else ""
                 , if bk then "k" else ""
                 , if bq then "q" else ""
                 ]
  in  if null s then "-" else s

epToFEN :: Maybe Square -> String
epToFEN Nothing     = "-"
epToFEN (Just (r, f)) = [toEnum (fromEnum 'a' + f), toEnum (fromEnum '1' + r)]

charToPiece :: Char -> Piece
charToPiece c = Piece color ptype
  where
    color = if c >= 'A' && c <= 'Z' then White else Black
    ptype = case toLower c of
      'p' -> Pawn
      'n' -> Knight
      'b' -> Bishop
      'r' -> Rook
      'q' -> Queen
      'k' -> King
      _   -> error $ "charToPiece: invalid piece char: " ++ [c]

pieceToChar :: Piece -> Char
pieceToChar (Piece White pt) = case pt of
  Pawn -> 'P'; Knight -> 'N'; Bishop -> 'B'; Rook -> 'R'; Queen -> 'Q'; King -> 'K'
pieceToChar (Piece Black pt) = case pt of
  Pawn -> 'p'; Knight -> 'n'; Bishop -> 'b'; Rook -> 'r'; Queen -> 'q'; King -> 'k'

-- Helper
splitOn :: Char -> String -> [String]
splitOn _ [] = [""]
splitOn d (c:cs)
  | c == d    = "" : splitOn d cs
  | otherwise = case splitOn d cs of
                  (w:ws) -> (c:w) : ws
                  []     -> [c : ""]  -- unreachable, splitOn always returns non-empty
