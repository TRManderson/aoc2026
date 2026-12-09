module Main where

import Control.Monad (forM)
import Control.Monad.State
import Data.Array
import Data.List
import Data.Maybe
import Debug.Trace

{-
# is an obstruction; no traces can pass through this tile.
. is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
\| is a vertical trace. It connects to the tiles above and below it.
- is a horizontal trace. It connects to its left and right.
The last four types of tiles are all corner-shaped traces:
F connects to the tile below it and the tile to the right.
7 connects to the tile below it and the tile to the left.
L connects to the tile above it and the tile to the right.
J connects to the tile above it and the tile to the left.
-}

type Board = Array (Int, Int) Char

mkBoard :: String -> Board
mkBoard txt = array bounds $ do
  (y, line) <- zip [0 ..] lined
  (x, c) <- zip [0 ..] line
  [((x, y), c)]
  where
    lined = lines txt
    bounds = ((0, 0), (length (head lined) - 1, length lined - 1))

connectsDown = ['|', 'F', '7']
connectsUp = ['|', 'L', 'J']
connectsLeft = ['-', 'J', '7']
connectsRight = ['-', 'F', 'L']
connects = ['-', '|', 'F', 'L', 'J', '7']
tiles = ['.', '#', '-', '|', 'F', 'L', 'J', '7']

tileCost '|' = 2
tileCost '-' = 3
tileCost 'F' = 5
tileCost '7' = 7
tileCost 'L' = 11
tileCost 'J' = 13
tileCost _ = 0

showBoard :: Board -> String
showBoard board =
  intercalate
    "\n"
    [ [board ! (x, y) | x <- [0 .. maxX]] | y <- [0 .. maxY]
    ]
  where
    ((_, _), (maxX, maxY)) = bounds board

solveA :: Board -> Integer
solveA board = numericSoln . snd . ($ board) . runState . run $ initUnfilled
  where
    initUnfilled = map fst . filter ((== '.') . snd) . assocs $ board
    check idx counts candidates = do
      arr <- get
      if inRange (bounds arr) idx then
        pure $ case arr ! idx of
          '.' -> connects
          '#' -> connects \\ candidates
          c -> (if c `elem` counts then candidates else connects \\ candidates)
      else 
        pure $ connects \\ candidates
    onlyOne [x] = Just x
    onlyOne _ = Nothing
    candidateSoln (x, y) =
      (fmap ((,) (x, y))) . onlyOne . foldr intersect tiles
        <$> sequenceA
          [ check (x, y - 1) connectsDown connectsUp,
            check (x, y + 1) connectsUp connectsDown,
            check (x - 1, y) connectsRight connectsLeft,
            check (x + 1, y) connectsLeft connectsRight
          ]
    step :: [(Int, Int)] -> State Board [(Int, Int)]
    step unfilled = do
      candidateUpdates <- catMaybes <$> forM unfilled candidateSoln
      -- modify $ traceWith showBoard . (// (traceShowId candidateUpdates))
      modify $ (// candidateUpdates)
      pure $ unfilled \\ map fst candidateUpdates
    run :: [(Int, Int)] -> State Board ()
    run starter = do
      after <- step starter
      if length starter == length after
        then
          pure ()
        else
          run after
    numericSoln :: Board -> Integer
    numericSoln lastBoard =
      sum
        [ tileCost c * (1 + (fromIntegral y) + 1000 * (fromIntegral x))
        | ((x, y), c) <- assocs lastBoard
        ]

main :: IO ()
main = print . solveA . mkBoard =<< getContents

--