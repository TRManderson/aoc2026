module Main where

import Data.List (elemIndex, sortOn)
import System.Environment (getArgs)
import Data.Ord ( Down(Down) ) 
import System.Exit (die)

instructions = "oygbvr"

tape = instructions ++ tape

solve :: [Char] -> [Char] -> Int
solve _ [] = 0
solve (x : xs) (i : is) = 1 + if i == x then solve xs is else solve xs (i : is)

main :: IO ()
main = do
  doRearrange <- getArgs >>= \case
    ["a"] -> pure id
    ["b"] -> pure . sortOn $ Down . (`elemIndex` instructions)
    x -> die ("Bad arguments: " ++ show x)
  pgm <- filter (`elem` instructions) <$> getContents
  print $ solve tape (doRearrange pgm)