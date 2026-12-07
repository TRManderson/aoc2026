module Main where

import Control.Monad.State.Strict
import Data.Attoparsec.Text
import Data.Map.Strict qualified as M
import Data.Text.IO qualified as TIO
import System.Environment (getArgs)
import Data.Graph.Inductive as G

data Instr = Coord String Int Int | Dist String Int Int String | Between String String String
  deriving (Eq, Show)

type InstrMap = M.Map String Instr

parser :: Parser [Instr]
parser = choice [coord, between, dist] `sepBy1'` endOfLine
  where
    ref = many1 letter
    between = Between <$> ref <* " is between " <*> ref <* " and " <*> ref
    coord = Coord <$> ref <* " is at " <*> decimal <* "," <*> decimal
    dist = Dist <$> ref <* " is " <*> signed decimal <* "," <*> signed decimal <* " from " <*> ref

construct :: [Instr] -> InstrMap
construct = foldr step M.empty
  where
    step :: Instr -> InstrMap -> InstrMap
    step i@(Coord ref _ _) = M.insert ref i
    step i@(Dist ref _ _ _) = M.insert ref i
    step i@(Between ref _ _) = M.insert ref i

solveA :: String -> InstrMap -> (Int, Int)
solveA key coordMap = calculate key
  where
    calculate k = case coordMap M.!? k of
      Just (Coord _ x y) -> (x, y)
      Just (Between _ a b) ->
        let (ax, ay) = calculate a
            (bx, by) = calculate b
         in ((ax + bx) `div` 2, (ay + by) `div` 2)
      Just (Dist _ dx dy target) -> let (tx, ty) = calculate target in (tx + dx, ty + dy)
      Nothing -> error $ "Unkonwn key: " ++ k

main :: IO ()
main = do
  parsed <-
    parseOnly ((parser <?> "many")) <$> TIO.getContents >>= \case
      Left err -> fail $ "Parse failure: " ++ err
      Right val -> pure val
  solveFn <-
    getArgs >>= \case
      ["a"] -> pure $ solveA "SHOVEL" . construct
      ["b"] -> fail "Not implemented"
      x -> fail ("Bad arguments: " ++ show x)
  print $ solveFn parsed
