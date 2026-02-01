module Chess.FENTest (tests) where

import Test.Tasty
import Test.Tasty.HUnit
import Chess.FEN (parseFEN, toFEN, startingFEN)
import Chess.Types (Color(..), PieceType(..), Piece(..), GameState(..))
import Data.Array ((!))

tests :: TestTree
tests = testGroup "Chess FEN"
  [ testCase "Parse starting FEN" $ do
      let gs = parseFEN startingFEN
      gsToMove gs @?= White
      gsHalfMove gs @?= 0
      gsFullMove gs @?= 1
      -- White king on e1 = (0,4)
      gsBoard gs ! (0, 4) @?= Just (Piece White King)
      -- Black king on e8 = (7,4)
      gsBoard gs ! (7, 4) @?= Just (Piece Black King)
      -- White pawn on e2 = (1,4)
      gsBoard gs ! (1, 4) @?= Just (Piece White Pawn)
      -- Empty square e4 = (3,4)
      gsBoard gs ! (3, 4) @?= Nothing

  , testCase "FEN round-trip: starting position" $ do
      let gs = parseFEN startingFEN
      toFEN gs @?= startingFEN

  , testCase "FEN round-trip: position with en passant" $ do
      let fen = "rnbqkbnr/pppppppp/8/4P3/8/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1"
      let gs = parseFEN fen
      toFEN gs @?= fen

  , testCase "FEN round-trip: position with partial castling" $ do
      let fen = "r3k2r/pppppppp/8/8/8/8/PPPPPPPP/R3K2R w Kq - 0 1"
      let gs = parseFEN fen
      toFEN gs @?= fen

  , testCase "FEN: black to move" $ do
      let fen = "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1"
      let gs = parseFEN fen
      gsToMove gs @?= Black
  ]
