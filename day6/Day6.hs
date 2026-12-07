module Main where

import Control.Monad (join, forM, forM_)
import Data.Attoparsec.Text hiding (take)
import Data.Function (on)
import Data.Graph.Inductive
  ( Gr,
    Graph,
    Node,
    undir, mkUGraph, level, nodes, neighbors,
  )
import Data.List (intersect, minimumBy, nub)
import Data.Text.IO qualified as TIO
import System.Environment (getArgs)
import System.Exit (die)
import Prelude hiding (lookup)
import Control.Monad.State.Strict
import Data.IntMap.Strict hiding (map, filter)
import Control.Monad.Loops (untilM_)
import qualified Data.Set as S

construct :: [(Int, Int)] -> Gr () ()
construct conn = undir $ mkUGraph (nub . map fst $ conn) conn

parseGraph :: Parser (Gr () ())
parseGraph = (construct . join) <$> parseLine `sepBy1` endOfLine
  where
    parseLine = do
      n <- decimal
      _ <- char '-'
      conn <- decimal `sepBy1` (char ',')
      pure $ [x | c <- conn, x <- [(n, c), (c, n)]]

solveA :: (Graph gr) => gr a b -> (Node, Int)
solveA gr = minimumBy (compare `on` snd) . fmap (\n -> (n, maximum . fmap snd . level n $ gr)) . nodes $ gr

type GridMap = IntMap (S.Set (Int, Int))

coords :: [(Int, (Int, Int))]
coords = 
  [ (1, (47, 30)),
    (2, (29, 59)),
    (3, (56, 35))
  ]
initMap :: GridMap
initMap = fromList [(n, S.singleton coord) | (n, coord) <- coords]

candidates :: Int -> (Int, Int) -> S.Set (Int, Int)
candidates dist (x, y) = S.fromList $ do
        n <- [0 .. dist]
        (dx, dy) <- [(n, dist - n), (0-n, dist - n), (n, 0-(dist - n)), (0-n, 0-(dist - n))]
        pure (x + dx, y + dy)


type GridState = State GridMap
updateCandidates :: Int -> S.Set (Int, Int) -> GridState Bool
updateCandidates key coords = do
  (alreadyDone, updateVal) <- gets (!? key) >>= pure . \case
    (Just coords') -> if (S.size coords') == 1 then (True, coords') else (False, S.intersection coords coords')
    Nothing -> (False, coords)
  modify (insert key updateVal)
  pure alreadyDone

-- solveB :: Graph gr => gr a b -> GridP
solveB gr = (!? 2026) . snd . runState process $ initMap
  where
    handleKnownNode node coord = do
      let levels = level node gr
      forM_ levels $ \(node', dist) -> do
        let possible = candidates dist coord
        updateCandidates node' possible
    buildInitGrid = mapM_ (uncurry handleKnownNode) coords
    populateNeighours gr node coord = do
      let possible = candidates 1 coord
      forM_ (neighbors gr node) $ \node' -> do
        updateCandidates node' possible
    rerun = do
      grid <- get
      let knownNodes = filter ((== 1) . S.size . snd) . toList $ grid
      forM_ knownNodes $ \(node, coordSet) -> do
        populateNeighours gr node (head . S.toList $ coordSet)
    isDone = \case
      (Just s) -> S.size s == 1
      _ -> False
    process = do
      buildInitGrid
      untilM_ rerun (isDone <$> gets (!? 2026))

main :: IO ()
main = do
  graph <-
    parseOnly parseGraph <$> TIO.getContents >>= \case
      Left err -> die $ "Parse failure: " ++ err
      Right val -> pure val
  getArgs >>= \case
    ["a"] -> print . solveA $ graph
    ["b"] -> print . solveB $ graph
    x -> fail ("Bad arguments: " ++ show x)