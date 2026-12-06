module Main where

import Data.Attoparsec.Text
import Data.Char (ord)
import Data.List (nub, sortOn)
import Numeric
import System.Environment (getArgs)
import qualified Data.Text.IO as T
import System.Exit (die)
import Data.Set(Set(..), member, insert, empty, toList)
import Control.Monad
import Control.Monad.State

data Instruction = App Char | Mul Char | Div Char | Repl Char Char | Octal | Backspace
  deriving (Show, Eq)

parser :: Parser [Instruction]
parser =
  (`sepBy` space) $
    "[" *> choice
        [ Repl <$> digit <* "->" <*> digit,
          App <$> digit,
          char '*' *> (Mul <$> digit),
          char '/' *> (Div <$> digit),
          "oct" *> pure Octal,
          "bksp" *> pure Backspace
        ]
      <* "]"

zero :: Int
zero = ord '0'

apply :: String -> Instruction -> String
apply n (App x) = if n == "0" then [x] else n ++ [x]
apply n (Mul x) = show $ read n * (ord x - zero)
apply n (Div x) = show $ read n `quot` (ord x - zero)
apply n (Repl a b) = foldr (\c ns -> if c == a then b : ns else c : ns) [] n
apply n Octal = ($ "") . showOct . (read :: String -> Int) $ n
apply [_] Backspace = "0"
apply [] Backspace = "0"
apply n Backspace = init n

genA :: [Instruction] -> [String]
genA instr = nub $ do
  i1 <- instr
  let n1 = apply "0" i1
  i2 <- instr
  let n2 = apply n1 i2
  i3 <- instr
  let n3 = apply n2 i3
  [n1, n2, n3]

step :: [Instruction] -> Set String -> [String] -> (Set String, [String])
step instrs seen check = (foldr insert seen next, next)
  where next = filter (\c -> (length c <= 4) && not (c `member` seen)) [apply c i | c <- check, i <- instrs]

genB :: [Instruction] -> [String]
genB instrs = toList $ go empty ["0"]
  where
    go seen [] = seen
    go seen check = let (seen', next) = step instrs seen check in go seen' next

main :: IO ()
main = do
  parsed <-
    parseOnly ((parser <?> "many")) <$> T.getContents >>= \case
      Left err -> die $ "Parse failure: " ++ err
      Right val -> pure val
  genSolns <- getArgs >>= \case
    ["a"] -> pure genA
    ["b"] -> pure genB
    x -> die ("Bad arguments: " ++ show x)
  print parsed
  print . sum . map read . genSolns $ parsed
  