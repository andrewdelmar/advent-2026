module Main where

import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Ratio ((%))
import Data.Set qualified as Set
import Gaussian

data Coord = Coord {x :: Rational, y :: Rational}
  deriving (Ord, Eq)

instance Gaussable Coord where
  a ~+ b = Coord (x a + x b) (y a + y b)
  negateg c = Coord (-x c) (-y c)
  c ~* s = Coord (x c * s) (y c * s)

instance Show Coord where
  show c = show (round $ x c) ++ "," ++ show (round $ y c)

parseCoord c = Coord (ai % 1) (bi % 1)
  where
    [a, b] = splitOn "," $ filter (/= '+') c
    (ai, bi) = (read a, read b)

parseRow line = case words line of
  [node, "is", "at", coord] -> Row (Map.singleton node (1)) (parseCoord coord)
  [node, "is", offset, "from", other] ->
    Row (Map.fromList [(node, 1), (other, -1)]) (parseCoord offset)
  [node, "is", "between", a, "and", b] ->
    Row (Map.fromList [(node, 1), (a, -1 % 2), (b, -1 % 2)]) (Coord 0 0)

main = do
  input <- readFile "input.txt"
  let rows = Set.fromList $ map parseRow $ lines input
      system = System rows
  putStrLn $ "Part1: " ++ (show $ solveFor "SHOVEL" system)
  putStrLn $ "Part2: " ++ (show $ solveFor "X" system)