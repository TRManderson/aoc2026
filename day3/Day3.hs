module Main where

import Data.Array
import System.Environment
import System.Exit

parseChar :: Char -> Bool
parseChar '#' = True
parseChar '.' = False
parseChar _ = error "bad char"

parse :: IO (Array (Int, Int) Bool)
parse = do
  rows <- filter ( (> 0). length) . lines <$> getContents
  let arrBounds = ((1, 1), (length . head $ rows, length rows))
      arrElems = do
        (y, row) <- zip [1..] rows
        (x, e) <- zip [1..] row
        pure $ ((x, y), parseChar e)
  pure $ array arrBounds arrElems


type Rotator = Int -> [[(Int, Int)]]

solve :: Rotator -> Array (Int, Int) Bool -> Int
solve rotator arr = length . filter id $ do
  let (_, (maxX, maxY)) = bounds arr
  n <- [1 .. (min maxX maxY) - 1]
  (ixx, ixy) <- indices arr
  if (ixx + n > maxX || ixy + n > maxY) then
    pure False
  else do
    rots <- rotator n
    pure . all (arr !). map (\(x, y) -> (ixx + x, ixy + y)) $ rots

genRots :: Rotator
genRots n = do
  shift <- [0..n-1]
  pure [(0+shift, 0), (0, n-shift), (n, shift), (n - shift, n)]

noRots :: Rotator
noRots n = [[(0, 0), (0, n), (n, 0), (n, n)]]

main :: IO ()
main = do
  rotator <- getArgs >>= \case
      ["a"] -> pure noRots
      ["b"] -> pure genRots
      x -> die ("Bad arguments: " ++ show x)
  arr <- parse
  print $ solve rotator arr
