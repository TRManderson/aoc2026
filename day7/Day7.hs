module Main where

-- import Data.Graph.Inductive as G

import Control.Monad
import Control.Monad.State.Strict
import Data.Attoparsec.Text
import Data.Complex
import Data.Map qualified as M
import Data.Text.IO qualified as TIO
import Numeric.LinearAlgebra
import System.Environment (getArgs)
import Numeric.LinearAlgebra.Static (linSolve)
import Debug.Trace
import Data.List (transpose)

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

-- data PtInfo = Ref String | Pt V2
-- data Edge = DistE PtInfo V2 PtInfo | BetweenE PtInfo PtInfo PtInfo

-- convert :: [Instr] -> State (M.Map String V2) [Edge]
-- convert [] = pure []
-- convert ((Coord ref pt):rest) = do
--   modify $ M.insert ref pt
--   convert rest
-- convert ((Dist source diff target):rest) = do
--   (:) DistE (Ref source) diff (Ref target) <$> convert rest
-- convert ((Between a b c):rest)

-- constructG :: [Instr] -> NodeMapM String Instr Gr (M.Map String (Int, Int))
-- constructG [] = pure M.empty
-- constructG ((Coord ref x y):rest) = do
--   insMapNodeM ref
--   M.insert ref (x, y) <$> constructG rest
-- constructG (i@(Dist ref dx dy target):rest) = do
--   insMapNodesM [ref, target]
--   insMapEdgeM (ref, target, i)
--   constructG rest
-- constructG (i@(Between x y z):rest) = do
--   insMapNodesM [x, y, z, "TRIO"]
--   insMapEdgesM [(x, y, i), (y, z, i), (x, z, i)]
--   constructG rest

-- tryBAgain instrs = print resolveOrder
--   where
--     imap = construct instrs
--     (cm, (nm, grDir)) = run G.empty (constructG instrs)
--     gr = undir grDir
--     xNode = case lookupNode "X" nm of
--       Just x -> x
--       Nothing -> error "No X node in graph"
--     order = reverse $ bfs xNode gr
--     resolveOrder = map (\n -> (lab gr n, lsuc gr n)) $ order

type RefMap = (M.Map String Int, Int)

type Builder = ([(Int, C)], C)

solveB :: String -> [Instr] -> (Double, Double)
solveB key instrs = fst . ($ (M.empty, 0)). runState $ do
  key' <- getRef key
  builders <- forM instrs oneInstr
  (_, varCount) <- get
  let
    system = fromRows . map (assoc varCount 0 . fst) $ builders
    consts = fromList . map snd $ builders
    soln = traceShowId $ system <\> consts
  pure . polar $ soln `atIndex` key'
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
      pure ([(n, 1)], (fromIntegral x) :+ (fromIntegral y))
    oneInstr (Dist ref x y target) = do
      r' <- getRef ref
      t' <- getRef target
      pure ([(r', 1), ( t', -1)], (fromIntegral x) :+ (fromIntegral y))
    oneInstr (Between a b c) = do
      a' <- getRef a
      b' <- getRef b
      c' <- getRef c
      pure ([(a', 2), (b', -1), (c', -1)], 0)
    
    


-- solveB :: [Instr] -> (Int, Int)
-- solveB allInstrs = fst $ runState (execute allInstrs) M.empty
--   where
--     execute instrs = do
--       remaining <- foldInstr instrs
--       found <- gets (M.!? "X")
--       if length remaining == length instrs
--         then do
--           m <- get
--           error $ "Stuck with " ++ show (length remaining) ++ " and " ++ show (M.size m) ++ " known\n" ++ show m
--         else
--           maybe (execute remaining) pure $ found
--     foldInstr [] = pure []
--     foldInstr ((Coord ref x y) : rest) = do
--       modify $ M.insert ref (x, y)
--       foldInstr rest
--     foldInstr (i@(Dist ref dx dy target) : rest) = do
--       gets (M.!? target) >>= \case
--         Just (x, y) -> do
--           modify $ M.insert ref (x + dx, y + dy)
--           foldInstr rest
--         _ -> do
--           gets (M.!? ref) >>= \case
--             Just (x, y) -> do
--               modify $ M.insert target (x - dx, y - dy)
--               foldInstr rest
--             _ -> (i :) <$> foldInstr rest
--     foldInstr (i@(Between ref a b) : rest) = do
--       (r', a', b') <- (,,) <$> gets (M.!? ref) <*> gets (M.!? a) <*> gets (M.!? b)
--       case (r', a', b') of
--         (Just _, Just _, Just _) -> foldInstr rest
--         (Nothing, Just (ax, ay), Just (bx, by)) -> do
--           modify $ M.insert ref (ax + bx `div` 2, ay + by `div` 2)
--           foldInstr rest
--         (Just (rx, ry), Just (ax, ay), Nothing) -> do
--           modify $ M.insert b (ax + 2 * (rx - ax), ay + 2 * (ry - ay))
--           foldInstr rest
--         (Just (rx, ry), Nothing, Just (bx, by)) -> do
--           modify $ M.insert a (bx + 2 * (rx - bx), by + 2 * (ry - by))
--           foldInstr rest
--         _ -> (i :) <$> foldInstr rest

main :: IO ()
main = do
  parsed <-
    parseOnly ((parser <?> "many")) <$> TIO.getContents >>= \case
      Left err -> fail $ "Parse failure: " ++ err
      Right val -> pure val
  getArgs >>= \case
    ["a"] -> print . solveA "SHOVEL" . construct $ parsed
    ["b"] -> print . solveB "SHOVEL" $ parsed
    x -> fail ("Bad arguments: " ++ show x)
