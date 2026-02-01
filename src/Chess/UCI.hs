module Chess.UCI
  ( runUCI
  ) where

import Chess.Types
import Chess.FEN (parseFEN, toFEN, startingFEN)
import Chess.Board (prettyBoard, squareToAlg, algToSquare, makeMove)
import Chess.MoveGen (generateLegalMoves, perft)
import Chess.Eval (evaluate, materialScore)
import Chess.Search (searchBestMove, SearchResult(..), bestMove, bestScore)
import System.IO (hFlush, stdout, hSetBuffering, BufferMode(..))
import Data.Char (toLower)

-- | Run the UCI-like text interface.
runUCI :: IO ()
runUCI = do
  hSetBuffering stdout LineBuffering
  putStrLn "Haskell Chess Engine"
  putStrLn "Commands: position [fen <FEN> | startpos] [moves ...], go depth <N>,"
  putStrLn "          d, moves, eval, perft <N>, quit"
  putStrLn ""
  loop (parseFEN startingFEN)

loop :: GameState -> IO ()
loop gs = do
  putStr "> "
  hFlush stdout
  input <- getLine
  let ws = words input
  case ws of
    ["quit"] -> putStrLn "Bye!" >> return ()
    ["d"]    -> putStrLn (prettyBoard gs) >> loop gs
    ["fen"]  -> putStrLn (toFEN gs) >> loop gs
    ["eval"] -> do
      putStrLn $ "Material: " ++ show (materialScore gs) ++ " cp"
      putStrLn $ "Eval (side to move): " ++ show (evaluate gs) ++ " cp"
      loop gs
    ("perft" : [n]) -> do
      let depth = read n :: Int
      mapM_ (\d -> do
        let count = perft d gs
        putStrLn $ "Depth " ++ show d ++ ": " ++ show count
        ) [1..depth]
      loop gs
    ["moves"] -> do
      let legalMoves = generateLegalMoves gs
      putStrLn $ "Legal moves (" ++ show (length legalMoves) ++ "):"
      mapM_ (\m -> putStrLn $ "  " ++ moveToUCI m) legalMoves
      loop gs
    ("go" : "depth" : [n]) -> do
      let depth = read n :: Int
          result = searchBestMove depth gs
      case bestMove result of
        Nothing -> putStrLn "No legal moves"
        Just m  -> do
          putStrLn $ "bestmove " ++ moveToUCI m
          putStrLn $ "score " ++ show (bestScore result) ++ " cp"
          putStrLn $ "nodes " ++ show (nodesSearched result)
      loop gs
    ("position" : rest) -> do
      let gs' = parsePosition rest
      loop gs'
    ("move" : moveStrs) -> do
      let gs' = applyMoveStrs moveStrs gs
      loop gs'
    [] -> loop gs
    _  -> do
      putStrLn $ "Unknown command: " ++ input
      loop gs

parsePosition :: [String] -> GameState
parsePosition ("startpos" : rest) =
  let gs = parseFEN startingFEN
  in  case rest of
        ("moves" : moveStrs) -> applyMoveStrs moveStrs gs
        _ -> gs
parsePosition ("fen" : rest) =
  let (fenParts, moveParts) = break (== "moves") rest
      fenStr = unwords fenParts
      gs = parseFEN fenStr
  in  case moveParts of
        ("moves" : moveStrs) -> applyMoveStrs moveStrs gs
        _ -> gs
parsePosition _ = parseFEN startingFEN

applyMoveStrs :: [String] -> GameState -> GameState
applyMoveStrs [] gs = gs
applyMoveStrs (s:ss) gs =
  case parseUCIMove s gs of
    Nothing -> error $ "Invalid move: " ++ s
    Just m  -> applyMoveStrs ss (makeMove m gs)

-- | Parse a UCI move string like "e2e4" or "e7e8q".
parseUCIMove :: String -> GameState -> Maybe Move
parseUCIMove s gs
  | length s < 4 = Nothing
  | otherwise =
      let fromSq = algToSquare (take 2 s)
          toSq   = algToSquare (take 2 (drop 2 s))
          promo  = if length s >= 5 then Just (drop 4 s) else Nothing
          legalMoves = generateLegalMoves gs
      in  case (fromSq, toSq) of
            (Just f, Just t) ->
              let matching = filter (\m -> moveFrom m == f && moveTo m == t) legalMoves
              in  case promo of
                    Just [p] -> let pt = charToPromo (toLower p)
                                in  case filter (\m -> isPromoTo pt m) matching of
                                      (m:_) -> Just m
                                      []    -> Nothing
                    _ -> case matching of
                           (m:_) -> Just m
                           []    -> Nothing
            _ -> Nothing

isPromoTo :: PieceType -> Move -> Bool
isPromoTo pt m = case moveType m of
  Promotion pt' -> pt == pt'
  _             -> False

charToPromo :: Char -> PieceType
charToPromo 'q' = Queen
charToPromo 'r' = Rook
charToPromo 'b' = Bishop
charToPromo 'n' = Knight
charToPromo _   = Queen

-- | Convert a move to UCI string format.
moveToUCI :: Move -> String
moveToUCI m =
  squareToAlg (moveFrom m) ++ squareToAlg (moveTo m) ++ promoStr
  where
    promoStr = case moveType m of
      Promotion Queen  -> "q"
      Promotion Rook   -> "r"
      Promotion Bishop -> "b"
      Promotion Knight -> "n"
      _                -> ""
