module Main where

import Data.List (elemIndex, sortOn)
import System.Environment (getArgs)
import Data.Ord ( Down(Down) ) 
import System.Exit (die)

instructions :: [Char]
instructions = "oygbvr"

solve :: [Char] -> Int
solve = step tape
  where
    tape = instructions ++ tape
    step _ [] = 0
    step (x : xs) (i : is) = 1 + if i == x then step xs is else step xs (i : is)
    step [] _ = error "Expects infinite tape"

main :: IO ()
main = do
  doRearrange <- getArgs >>= \case
    ["a"] -> pure id
    ["b"] -> pure . sortOn $ Down . (`elemIndex` instructions)
    x -> fail ("Bad arguments: " ++ show x)
  pgm <- filter (`elem` instructions) <$> getContents
  print . solve . doRearrange $ pgm