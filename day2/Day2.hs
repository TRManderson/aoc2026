module Main where

import Data.List (elemIndex, sortOn)
import System.Environment (getArgs)
import Data.Ord ( Down(Down) ) 

instructions = "oygbvr"

tape = instructions ++ tape

solve :: [Char] -> [Char] -> Int
solve _ [] = 0
solve (x : xs) [i] = if i == x then 1 else 1 + solve xs [i]
solve (x : xs) (i : is) = 1 + if i == x then solve xs is else solve xs (i : is)

main :: IO ()
main = do
  args <- getArgs
  doRearrange <- case args of
    "a" : _ -> pure id
    "b" : _ -> pure $ sortOn (Down . (`elemIndex` instructions))
  pgm <- filter (`elem` instructions) <$> getContents
  print $ solve tape (doRearrange pgm)