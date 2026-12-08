module Main where

-- import Data.Graph.Inductive as G

import Control.Monad
import Control.Monad.State.Strict
import Data.Attoparsec.Text
import Data.Map qualified as M
import Data.Text.IO qualified as TIO
import Numeric.LinearAlgebra
import System.Environment (getArgs)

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
solveA key instrMap = calculate key
  where
    calculate k = case instrMap M.!? k of
      Just (Coord _ x y) -> (x, y)
      Just (Between _ a b) ->
        let (ax, ay) = calculate a
            (bx, by) = calculate b
         in ((ax + bx) `div` 2, (ay + by) `div` 2)
      Just (Dist _ dx dy target) -> let (tx, ty) = calculate target in (tx + dx, ty + dy)
      Nothing -> error $ "Unkonwn key: " ++ k

type RefMap = (M.Map String Int, Int)

type Builder = ([(Int, R)], Vector R)

solveB :: String -> [Instr] -> (R, R)
solveB key instrs = fst . ($ (M.empty, 0)). runState $ do
  key' <- getRef key
  builders <- forM instrs oneInstr
  (_, varCount) <- get
  let
    system = fromRows . map (assoc varCount 0 . fst) $ builders
    consts = fromRows . map snd $ builders
    soln = linearSolveSVD system consts
  pure (soln `atIndex` (key', 0), soln `atIndex` (key', 1))
  where
    getRef :: String -> State RefMap Int
    getRef ref = do
      (indexMap, next) <- get
      case indexMap M.!? ref of
        Just n -> pure n
        Nothing -> do
          put (M.insert ref next indexMap, next + 1)
          pure next
    oneInstr :: Instr -> State RefMap Builder
    oneInstr (Coord ref x y) = do
      n <- getRef ref
      pure ([(n, 1)], 2 |> [fromIntegral x, fromIntegral y])
    oneInstr (Dist ref x y target) = do
      r' <- getRef ref
      t' <- getRef target
      pure ([(r', 1), ( t', -1)], 2 |> [fromIntegral x,fromIntegral y])
    oneInstr (Between a b c) = do
      a' <- getRef a
      b' <- getRef b
      c' <- getRef c
      pure ([(a', -2), (b', 1), (c', 1)], 2 |> [0,0])


main :: IO ()
main = do
  parsed <-
    parseOnly ((parser <?> "many")) <$> TIO.getContents >>= \case
      Left err -> fail $ "Parse failure: " ++ err
      Right val -> pure val
  getArgs >>= \case
    ["a"] -> print . solveA "SHOVEL" . construct $ parsed
    ["b"] -> print . solveB "X" $ parsed
    x -> fail ("Bad arguments: " ++ show x)
