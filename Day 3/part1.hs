import Data.Set qualified as Set

treeSet input =
  Set.fromList
    [(x, y) | (l, y) <- zip (lines input) [1 ..], (e, x) <- zip l [1 ..], e == '#']

isSquare trees x y size =
  all (`elem` trees) [(x, y), (x + size, y), (x + size, y + size), (x, y + size)]

numSquares trees x y sizeX sizeY =
  length $ filter (isSquare trees x y) [1 .. maxSize]
  where
    maxSize = min (sizeX - x) (sizeY - y)

totalSquares trees sizeX sizeY =
  sum [numSquares trees x y sizeX sizeY | (x, y) <- coords]
  where
    coords = [(x, y) | x <- [1 .. sizeX - 1], y <- [1 .. sizeY - 1], (x, y) `elem` trees]

main = do
  input <- readFile "input.txt"
  let sizeY = length $ lines input
      sizeX = (length input) `div` sizeY
      trees = treeSet input
  print $ totalSquares trees sizeX sizeY