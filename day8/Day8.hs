module Main where

import System.Environment ( getArgs )


{-
initLength = 5
char 16 =
4 iterations

sqrt (2 * nth triangular number) = n

5.65

abcde a cb edc caed ebcae
abcdeacbedccaed


1
3
6
10

abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
11 * 2
generate :: Queue Char
step :: Integer -> Queue Char -> ([Char], Queue Char)

-}

partA :: String -> Int -> Int -> String
partA seed start size = take size . drop (start - 1) . snd $ builtString
  where
    step n input = (input ++) . reverse . take n . drop (n-1) $ input
    builtString = until (\(n, _) -> (n*n `div` 2) >= (size + start) ) (\(n, input) -> (n+1, step n input)) $ (1, seed)

partB :: String -> Integer -> Integer -> String
partB seed start size = undefined


main = do
  [seed, start, size] <- getArgs
  print $ partA seed (read start) (read size)