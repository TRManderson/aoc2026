module Main where

import Control.Monad (forM, unless, msum)
import Control.Monad.State
import Data.Array
import Data.List hiding ((!?))
import Data.Maybe
import Debug.Trace
import Control.Monad.Logic 
import Control.Applicative
import qualified Data.Set as S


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
    ] ++ "\n"
  where
    ((_, _), (maxX, maxY)) = bounds board

type Candidate = ((Int, Int), Char)

(!?) :: Ix i => Array i a -> i -> Maybe a
arr !? idx = if inRange (bounds arr) idx then Just (arr ! idx) else Nothing

choose = foldr ((<|>) . pure) empty

check :: (Int, Int) -> [Char] -> [Char] -> Board -> [Char]
check idx counts candidates board = case board !? idx of
  Just '.' -> connects
  Just '#' -> connects \\ candidates
  Just c -> if c `elem` counts then candidates else connects \\ candidates
  Nothing -> connects \\ candidates
candidateSolns :: (Int, Int) -> Board -> [Candidate]
candidateSolns (x, y) board =
  (fmap ((,) (x, y))) . foldr intersect connects <$> flip sequenceA board $ [
    check (x, y - 1) connectsDown connectsUp,
    check (x, y + 1) connectsUp connectsDown,
    check (x - 1, y) connectsRight connectsLeft,
    check (x + 1, y) connectsLeft connectsRight] 

executeA :: State Board [(Int, Int)]
executeA = initUnfilled >>= run
  where
    initUnfilled = gets $ map fst . filter ((== '.') . snd) . assocs
    onlyOne [x] = Just x
    onlyOne _ = Nothing
    step :: [(Int, Int)] -> State Board [(Int, Int)]
    step unfilled = do
      candidateUpdates <- catMaybes . map onlyOne <$> forM unfilled (gets . candidateSolns)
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

solveA board = numericSoln $ execState executeA board

executeB :: Board -> Logic Board
executeB initBoard = resolve initUnfilled initBoard
  where
    initUnfilled = map fst . filter ((== '.') . snd) . assocs $ initBoard
    finished :: Board -> Bool
    finished board = S.fromList initUnfilled `S.difference` allSeen == S.empty
      where
      allSeen = flip execState S.empty $ step (0,0)
      step pt@(x,y) = do
        seen <- get
        modify $ S.insert pt
        if pt `S.member` seen then pure True else case board !? pt of
          Just '-' -> (&&) <$> verify (x+1, y) connectsLeft <*> verify (x-1, y) connectsRight
          Just '|' -> (&&) <$> verify (x, y-1) connectsDown <*> verify (x, y+1) connectsUp
          Just 'F' -> (&&) <$> verify (x+1, y) connectsLeft <*> verify (x, y+1) connectsUp
          Just 'J' -> (&&) <$> verify (x-1, y) connectsRight <*> verify (x, y-1) connectsDown
          Just '7' -> (&&) <$> verify (x-1, y) connectsRight <*> verify (x, y+1) connectsUp
          Just 'L' -> (&&) <$> verify (x+1, y) connectsLeft <*> verify (x, y-1) connectsDown
          _ -> pure False
        where
          verify pt' valid = case (`elem` valid) <$> (board !? pt') of
            Just True -> step pt'
            _ -> pure False
    resolve :: [(Int, Int)] -> Board -> Logic Board
    resolve [] board = if finished board then pure board else empty
    resolve (pt:xs) board = do
      candidate <- choose $ candidateSolns pt board
      resolve xs $ board // [candidate]

solveB board = map (traceShowId . numericSoln ) . observeMany 3 . executeB . execState executeA $ board

main :: IO ()
main = print . solveB . mkBoard =<< getContents
