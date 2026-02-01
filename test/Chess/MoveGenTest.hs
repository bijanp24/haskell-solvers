module Chess.MoveGenTest (tests) where

import Test.Tasty
import Test.Tasty.HUnit
import Chess.FEN (parseFEN, startingFEN)
import Chess.MoveGen (generateLegalMoves, perft)

tests :: TestTree
tests = testGroup "Chess Move Generation"
  [ testCase "Starting position: 20 legal moves" $ do
      let gs = parseFEN startingFEN
      length (generateLegalMoves gs) @?= 20

  , testCase "Perft depth 1: 20" $ do
      let gs = parseFEN startingFEN
      perft 1 gs @?= 20

  , testCase "Perft depth 2: 400" $ do
      let gs = parseFEN startingFEN
      perft 2 gs @?= 400

  , testCase "Perft depth 3: 8902" $ do
      let gs = parseFEN startingFEN
      perft 3 gs @?= 8902

  , testCase "Perft depth 4: 197281" $ do
      let gs = parseFEN startingFEN
      perft 4 gs @?= 197281

  , testCase "Kiwipete perft depth 1: 48" $ do
      let kiwipete = "r3k2r/p1ppqpb1/bn2pnp1/3PN3/1p2P3/2N2Q1p/PPPBBPPP/R3K2R w KQkq - 0 1"
      let gs = parseFEN kiwipete
      perft 1 gs @?= 48
  ]
