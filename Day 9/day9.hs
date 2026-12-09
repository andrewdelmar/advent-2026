import Data.Map qualified as Map
import Data.Set qualified as Set

-- A coord can represent a tile's location, or a direction if it's a unit.
type Coord = (Int, Int)

addCoord (ax, ay) (bx, by) = ((ax + bx), (ay + by))

negCoord (x, y) = (-x, -y)

[north, east, south, west] = [(0, -1), (1, 0), (0, 1), (-1, 0)]

everyDir = Set.fromList [north, east, south, west]

type Tile = Set.Set Coord

parseTile '#' = Set.empty
parseTile '.' = Set.fromList [north, east, south, west]
parseTile '|' = Set.fromList [north, south]
parseTile '-' = Set.fromList [east, west]
parseTile 'F' = Set.fromList [east, south]
parseTile '7' = Set.fromList [south, west]
parseTile 'L' = Set.fromList [north, east]
parseTile 'J' = Set.fromList [north, west]

cost (x, y) tile = baseCost tile * (1 + x * 1000 + y)

baseCost tile
  | tile == parseTile '|' = 2
  | tile == parseTile '-' = 3
  | tile == parseTile 'F' = 5
  | tile == parseTile '7' = 7
  | tile == parseTile 'L' = 11
  | tile == parseTile 'J' = 13
  | otherwise = 0

totalCost tiles = sum $ Map.mapWithKey cost tiles

getTile tiles c = case Map.lookup c tiles of
  Just t -> t
  Nothing -> Set.empty

-- True if a neighbor in a given direction can theoretically connect.
neighborCanCon coord tiles dir =
  let neighbor = getTile tiles (coord `addCoord` dir)
   in Set.member (negCoord dir) neighbor

-- Remove any connection where a neighbor can't connect to this tile.
trimCons tiles coord tile = Set.filter (neighborCanCon coord tiles) tile

-- True if a neighbor in a given direction must connect.
neighborMustCon coord tiles dir =
  let neighbor = getTile tiles (coord `addCoord` dir)
   in if Set.size neighbor == 2
        then
          Set.member (negCoord dir) neighbor
        else False

-- Set this tile to the required connections if exactly two are required from neighbors.
setIfRequired tiles coord tile =
  let required = Set.filter (neighborMustCon coord tiles) everyDir
   in if Set.size required == 2 then required else tile

-- The next direction you must travel when entering a tile from fromDir.
nextLoopDir tiles coord fromDir
  | [onlyReq] <- Set.toList otherRequired = Just onlyReq
  | [onlyCon] <- Set.toList otherCon = Just onlyCon
  | otherwise = Nothing
  where
    required = Set.filter (neighborMustCon coord tiles) everyDir
    otherRequired = Set.delete fromDir required
    otherCon = Set.delete fromDir (getTile tiles coord)

-- The length of the final, complete loop.
completeLoopSize = Map.size . Map.filter ((/= 0) . Set.size)

-- True if connecting to this tile from start, from the direction fromDir would form a loop that is too small.
formsDudLoop start dist tiles coord fromDir
  | coord == start && dist < completeLoopSize tiles = True
  | Just next <- (nextLoopDir tiles coord fromDir) = formsDudLoop start (dist + 1) tiles (coord `addCoord` next) (negCoord next)
  | otherwise = False

-- Trim all possible connections that would form a dud loop.
trimDudLoopCons tiles coord tile
  | Set.size tile == 2 = tile
  | otherwise =
      Set.filter (\dir -> not $ formsDudLoop coord 1 tiles (coord `addCoord` dir) (negCoord dir)) tile

-- Update tiles based on possible connections and required connections.
iterTiles tiles =
  let trimmed = Map.mapWithKey (trimCons tiles) tiles
   in Map.mapWithKey (setIfRequired trimmed) trimmed

-- Update tiles based on possible connections, required connections, and rule out connections that would form a dud loop.
superIterTiles tiles =
  let trimmed = Map.mapWithKey (trimCons tiles) tiles
      withRequired = Map.mapWithKey (setIfRequired trimmed) trimmed
   in Map.mapWithKey (trimDudLoopCons withRequired) withRequired

iterTillStable func acc
  | acc == next = acc
  | otherwise = iterTillStable func next
  where
    next = func acc

main = do
  input <- readFile "input.txt"
  let tiles = Map.fromList [((x, y), parseTile c) | (l, y) <- zip (lines input) [0 ..], (c, x) <- zip l [0 ..]]
      trimmed = iterTillStable iterTiles tiles
      superTrimmed = iterTillStable superIterTiles trimmed

  putStrLn $ "Part1: " ++ (show $ totalCost trimmed)
  putStrLn $ "Part2: " ++ (show $ totalCost superTrimmed)