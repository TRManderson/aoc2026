module Main where

import Data.List (sortOn)
import Data.Map (alter, empty, toList)
import System.Environment (getArgs)
import System.Exit (die)

increment :: Maybe Int -> Maybe Int
increment (Nothing) = Just 1
increment (Just x) = Just (x + 1)

main :: IO ()
main = do
  args <- getArgs
  applyReverse <- case args of
    "a" : _ -> pure reverse
    "b" : _ -> pure id
    x -> die ("Bad arguments" ++ show x)
  entries <- map read . lines <$> getContents
  let counter = ($ empty) . foldr (.) id . map (alter increment) $ (entries :: [Int])
      sorted = applyReverse . sortOn snd . toList $ counter
  case map fst sorted of
    a : b : c : _ -> print (a * b * c)
    x -> die ("Only " ++ (show $ length x) ++ " entries in list")
