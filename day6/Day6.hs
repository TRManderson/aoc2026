module Main where

import Control.Monad (join)
import Data.Attoparsec.Text hiding (take)
import Data.Function (on)
import Data.Graph.Inductive
  ( Gr,
    Graph,
    Node,
    bfsWith,
    bfsnWith,
    esp,
    level,
    mkUGraph,
    nodes,
    udff,
  )
import Data.IntMap.Strict (IntMap, Key, fromList, insert, lookup, (!?))
import Data.List (intersect, minimumBy, nub, transpose)
import Data.Text.IO qualified as TIO
import Data.Tree (foldTree)
import System.Environment (getArgs)
import System.Exit (die)
import Prelude hiding (lookup)

construct :: [(Int, Int)] -> Gr () ()
construct conn = mkUGraph (nub . map fst $ conn) conn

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


coords :: [(Int, (Int, Int))]
coords =
    [ (1, (47, 30)),
      (2, (29, 59)),
      (3, (56, 35))
    ]

solveB :: MonadFail m => Gr () () -> m a
solveB gr = fail "idk"

main :: IO ()
main = do
  graph <-
    parseOnly parseGraph <$> TIO.getContents >>= \case
      Left err -> die $ "Parse failure: " ++ err
      Right val -> pure val
  getArgs >>= \case
    ["a"] -> print . solveA $ graph
    ["b"] -> solveB $ graph
    x -> fail ("Bad arguments: " ++ show x)