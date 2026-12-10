module Main where

import Control.Monad (forM, unless, msum)
import Control.Monad.State
import Data.Array
import Data.List hiding ((!?))
import Data.Maybe
import Debug.Trace
import Control.Monad.Logic 
import Control.Applicative


type Board = Array (Int, Int) Char

mkBoard :: String -> Board
mkBoard txt = array mkBounds $ do
  (y, line) <- zip [0 ..] lined
  (x, c) <- zip [0 ..] line
  [((x, y), c)]
  where
    lined = lines txt
    mkBounds = ((0, 0), (length (head lined) - 1, length lined - 1))

{-
# is an obstruction; no traces can pass through this tile.
. is a damaged trace. A trace clearly was supposed to be here, but you can't tell what shape it needs to be.
| is a vertical trace. It connects to the tiles above and below it.
- is a horizontal trace. It connects to its left and right.
The last four types of tiles are all corner-shaped traces:
F connects to the tile below it and the tile to the right.
7 connects to the tile below it and the tile to the left.
L connects to the tile above it and the tile to the right.
J connects to the tile above it and the tile to the left.
-}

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

type Candidate = ((Int, Int), Char)

(!?) :: Ix i => Array i a -> i -> Maybe a
arr !? idx = if inRange (bounds arr) idx then Just (arr ! idx) else Nothing

choose = foldr ((<|>) . pure) empty

check :: (Int, Int) -> [Char] -> [Char] -> State Board [Char]
check idx counts candidates = gets (!? idx) >>= pure . \case
  Just '.' -> connects
  Just '#' -> connects \\ candidates
  Just c -> if c `elem` counts then candidates else connects \\ candidates
  Nothing -> connects \\ candidates
candidateSolns :: (Int, Int) -> State Board [Candidate]
candidateSolns (x, y) =
  (fmap ((,) (x, y))) . foldr intersect connects
    <$> sequenceA
      [ check (x, y - 1) connectsDown connectsUp,
        check (x, y + 1) connectsUp connectsDown,
        check (x - 1, y) connectsRight connectsLeft,
        check (x + 1, y) connectsLeft connectsRight
      ]

executeA :: State Board [(Int, Int)]
executeA = initUnfilled >>= run
  where
    initUnfilled = gets $ map fst . filter ((== '.') . snd) . assocs
    onlyOne [x] = Just x
    onlyOne _ = Nothing
    step :: [(Int, Int)] -> State Board [(Int, Int)]
    step unfilled = do
      candidateUpdates <- catMaybes . map onlyOne <$> forM unfilled candidateSolns
      modify $ (// candidateUpdates)
      pure $ unfilled \\ map fst candidateUpdates
    run :: [(Int, Int)] -> State Board [(Int, Int)]
    run starter = do
      after <- step starter
      if length starter == length after then
        pure after
      else
        run after


numericSoln :: Board -> Integer
numericSoln lastBoard =
  sum
    [ tileCost c * (1 + (fromIntegral y) + 1000 * (fromIntegral x))
    | ((x, y), c) <- assocs lastBoard
    ]

solveA board = numericSoln . snd $ runState executeA board

executeB :: LogicT (State Board) Board
executeB = lift executeA >>= resolve
  where
    -- initUnfilled = gets $ map fst . filter ((== '.') . snd) . assocs
    resolve :: [(Int, Int)] -> LogicT (State Board) Board
    resolve [] = get
    resolve (pt:xs) = do
      candidates <- lift . candidateSolns $ pt
      if candidates == [] then empty else do
        candidate <- choose candidates
        modify $ (// [candidate])
        resolve xs

solveB board = numericSoln . traceWith showBoard . head . fst . flip runState board . observeAllT $ executeB

main :: IO ()
main = print . solveB . mkBoard =<< getContents
