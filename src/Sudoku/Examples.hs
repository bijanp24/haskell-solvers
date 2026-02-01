module Sudoku.Examples
  ( easy1
  , medium1
  , hard1
  , hardInkala
  , evil1
  ) where

-- | Easy puzzle - solvable by naked singles alone
easy1 :: String
easy1 = concat
  [ "53..7...."
  , "6..195..."
  , ".98....6."
  , "8...6...3"
  , "4..8.3..1"
  , "7...2...6"
  , ".6....28."
  , "...419..5"
  , "....8..79"
  ]

-- | Medium puzzle
medium1 :: String
medium1 = concat
  [ "..9748..."
  , "7........"
  , ".2.1.9..."
  , "..7...24."
  , ".64.1.59."
  , ".98...3.."
  , "...8.3.2."
  , "........6"
  , "...2759.."
  ]

-- | Hard puzzle - requires backtracking
hard1 :: String
hard1 = concat
  [ ".....6..2"
  , "..8..5..1"
  , "6..4....."
  , ".7.....4."
  , "3..7.2..9"
  , ".4.....6."
  , ".....1..7"
  , "1..5..9.."
  , "5..8....."
  ]

-- | Arto Inkala's "world's hardest sudoku"
hardInkala :: String
hardInkala = concat
  [ "8........"
  , "..36....."
  , ".7..9.2.."
  , ".5...7..."
  , "....457.."
  , "...1...3."
  , "..1....68"
  , "..85...1."
  , ".9....4.."
  ]

-- | Another difficult puzzle
evil1 :: String
evil1 = concat
  [ "..53....."
  , "8......2."
  , ".7..1.5.."
  , "4....53.."
  , ".1..7...6"
  , "..32...8."
  , ".6.5....9"
  , "..4....3."
  , ".....97.."
  ]
