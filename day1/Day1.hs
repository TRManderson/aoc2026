module Main where

import Data.List (sortOn)
import Data.Map (alter, empty, toList)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do 
  applyReverse <- getArgs >>= \case
    ["a"] -> pure reverse
    ["b"] -> pure id
    x -> die ("Bad arguments: " ++ show x)
  entries <- map read . lines <$> getContents
  let
      increment = Just . maybe (1 :: Int) (+1)
      counter = foldr (alter increment) empty $ (entries :: [Int])
      sorted = applyReverse . sortOn snd . toList $ counter
  case map fst sorted of
    a : b : c : _ -> print (a * b * c)
    x -> die ("Only " ++ (show $ length x) ++ " entries in list")
