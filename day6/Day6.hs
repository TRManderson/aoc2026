module Main where

import Control.Monad (forM_, join)
import Control.Monad.Loops (untilM_)
import Control.Monad.State.Strict
import Data.Attoparsec.Text hiding (take)
import Data.Function (on)
import Data.Graph.Inductive
  ( Gr,
    Graph,
    Node,
    level,
    mkUGraph,
    neighbors,
    nodes,
    undir,
  )
import Data.IntMap.Strict hiding (filter, map)
import Data.List (minimumBy, nub)
import Data.Set qualified as S
import Data.Text.IO qualified as TIO
import System.Environment (getArgs)
import Prelude hiding (lookup)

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

initCoords :: [(Int, (Int, Int))]
initCoords =
  [ (1, (47, 30)),
    (2, (29, 59)),
    (3, (56, 35))
  ]

initMap :: GridMap
initMap = fromList [(n, S.singleton coord) | (n, coord) <- initCoords]

candidates :: Int -> (Int, Int) -> S.Set (Int, Int)
candidates dist (x, y) = S.fromList $ do
  n <- [0 .. dist]
  (dx, dy) <- [(n, dist - n), (0 - n, dist - n), (n, 0 - (dist - n)), (0 - n, 0 - (dist - n))]
  pure (x + dx, y + dy)

type GridState = State GridMap

solveB :: (Graph gr) => gr a b -> Maybe (S.Set (Int, Int))
solveB gr = (!? 2026) . snd . runState process $ initMap
  where
    updateCandidates key coords = modify $ upsert (maybe coords $ S.intersection coords) key
    buildInitGrid = forM_ initCoords $ \(node, coord) -> do
      let levels = level node gr
      forM_ levels $ \(node', dist) -> do
        let possible = candidates dist coord
        updateCandidates node' possible
    rerun = do
      grid <- get
      let knownNodes = filter ((== 1) . S.size . snd) . toList $ grid
      forM_ knownNodes $ \(node, coordSet) -> do
        let possible = candidates 1 (head . S.toList $ coordSet)
        forM_ (neighbors gr node) $ \node' -> do
          updateCandidates node' possible
    isDone = gets (maybe False ((== 1) . S.size) . (!? 2026))
    process = do
      buildInitGrid
      untilM_ rerun isDone

main :: IO ()
main = do
  graph <-
    parseOnly parseGraph <$> TIO.getContents >>= \case
      Left err -> fail $ "Parse failure: " ++ err
      Right val -> pure val
  getArgs >>= \case
    ["a"] -> print . solveA $ graph
    ["b"] -> print . solveB $ graph
    x -> fail ("Bad arguments: " ++ show x)