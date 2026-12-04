module Main where

import System.Environment (getArgs)
import System.Exit (die)
import Data.Foldable (find)
import Control.Monad (join)

parse :: String -> [Maybe Char]
parse = map (\c -> if c `elem` "roygbv"  then Just c else Nothing)



attempt ::  Int -> [Maybe Char] -> [Maybe Char]
attempt n = genCandidate 0 (replicate n Nothing)
  where 
    genCandidate len candidate [] = take n . drop (n - (len `mod` n)) . cycle $ candidate
    genCandidate idx (Nothing:cs) (Just c:bar) = genCandidate (idx+1) (cs ++ [Just c]) bar
    genCandidate idx (Just c:cs) (Just b:bar) = if c == b then genCandidate (idx+1) (cs ++ [Just c]) bar else []
    genCandidate idx (c:cs) (Nothing:bar) = genCandidate (idx+1) (cs ++ [c]) bar
    genCandidate _ [] _ = error "Bad case"

solveOne :: [Maybe Char] -> Int
solveOne barcode = maybe 0 length . find (/= []) $ attempts
    where attempts = map (\n -> attempt n barcode) [1..]

main :: IO ()
main = do
  useSolve <- getArgs >>= \case
    ["a"] -> pure (\solve -> sum . map solve)
    ["b"] -> pure (\solve -> solve . join)
    x -> die ("Bad arguments: " ++ show x)
  parsed <- map parse . lines <$> getContents
  print . useSolve solveOne $ parsed