module Main where

import Control.Monad.State.Strict
import Data.Attoparsec.Text
import Data.Map.Strict qualified as M
import Data.Text.IO qualified as TIO
import System.Environment (getArgs)
import Data.Graph.Inductive as G
import Debug.Trace (trace, traceShow)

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

construct :: InstrMap -> [Instr] -> InstrMap
construct = foldr step
  where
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

solveB :: [Instr] -> (Int, Int)
solveB allInstrs = fst $ runState (execute allInstrs) M.empty
  where
    execute instrs = do
      remaining <- foldInstr instrs
      found <- gets (M.!? "X")
      size <- gets M.size
      if length instrs /= length remaining 
        then
          maybe (execute remaining) pure $ traceShow (length remaining, size) found
        else do
          coordMap <- get
          pure $ solveA "X" . construct (M.fromList [
              (ref, (Coord ref x y)) | (ref, (x, y)) <- M.assocs coordMap
            ]) $ remaining
    foldInstr [] = pure []
    foldInstr ((Coord ref x y) : rest) = do
      modify $ M.insert ref (x, y)
      foldInstr rest
    foldInstr (i@(Dist ref dx dy target) : rest) = do
      gets (M.!? target) >>= \case
        Just (x, y) -> do
          modify $ M.insert ref (x + dx, y + dy)
          foldInstr rest
        _ -> do
          gets (M.!? ref) >>= \case
            Just (x, y) -> do
              modify $ M.insert target (x - dx, y - dy)
              foldInstr rest
            _ -> (i :) <$> foldInstr rest
    foldInstr (i@(Between ref a b) : rest) = do
      (r', a', b') <- (,,) <$> gets (M.!? ref) <*>  gets (M.!? a) <*> gets (M.!? b)
      case (r', a', b') of
        (Just _, Just _, Just _) -> foldInstr rest
        (Nothing, Just (ax, ay), Just (bx, by)) -> do
          modify $ M.insert ref (ax + bx `div` 2, ay + by `div` 2)
          foldInstr rest
        (Just (rx, ry), Just (ax, ay), Nothing) -> do
          modify $ M.insert ref (ax + 2*(rx - ax), ay + 2*(ry - ay))
          foldInstr rest
        (Just (rx, ry), Nothing, Just (bx, by)) -> do
          modify $ M.insert ref (bx + 2*(rx - bx), by + 2*(ry - by))
          foldInstr rest
        _ -> (i :) <$> foldInstr rest

main :: IO ()
main = do
  parsed <-
    parseOnly ((parser <?> "many")) <$> TIO.getContents >>= \case
      Left err -> fail $ "Parse failure: " ++ err
      Right val -> pure val
  getArgs >>= \case
    ["a"] -> print . solveA "SHOVEL" . construct M.empty $ parsed
    ["b"] -> print . solveB $ parsed
    x -> fail ("Bad arguments: " ++ show x)
