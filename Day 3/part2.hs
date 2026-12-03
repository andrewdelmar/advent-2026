import Data.Set qualified as Set

treeSet input =
  Set.fromList
    [(x, y) | (l, y) <- zip (lines input) [1 ..], (e, x) <- zip l [1 ..], e == '#']

isRotSquare trees x y ou ov =
  all
    (`elem` trees)
    [(x, y), (x + ou, y + ov), (x + ou - ov, y + ou + ov), (x - ov, y + ou)]

numRotSquares trees x y sizeX sizeY =
  let maxU = min (sizeX - x) (sizeY - y)
      maxV = min (sizeY - y) (x - 1)
      offsets = [(ou, ov) | ou <- [1 .. maxU], ov <- [0 .. maxV]]
   in length $ filter (uncurry (isRotSquare trees x y)) offsets

totalRotSquares trees sizeX sizeY =
  sum [numRotSquares trees x y sizeX sizeY | (x, y) <- coords]
  where
    coords = [(x, y) | x <- [1 .. sizeX - 1], y <- [1 .. sizeY - 1], (x, y) `elem` trees]

main = do
  input <- readFile "input.txt"
  let sizeY = length $ lines input
      sizeX = (length input) `div` sizeY
      trees = treeSet input
  print $ totalRotSquares trees sizeX sizeY