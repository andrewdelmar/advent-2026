import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Set qualified as Set

dirs = Set.fromList [(-1, 0), (1, 0), (0, -1), (0, 1)]

addCoord (ax, ay) (bx, by) = (ax + bx, ay + by)

tilesWhere pred board = [(x, y) | (l, y) <- zip board [0 ..], (c, x) <- zip l [0 ..], pred c]

-- Helper that should contain a (cost + heuristic) and node for A*.
-- This is intended to be used in a set, where Ord can let it act as a priority queue based on cost.
data SearchState a = SearchState Integer a
  deriving (Eq, Ord)

-- A* with a functions to supply neighbors, heuristics and test for goal conditions for a given tile.
-- It returns a map of costs to traversed tiles.
aStarFrom :: (Ord a) => (a -> Set.Set a) -> (a -> Integer) -> (a -> Bool) -> a -> Map.Map a Integer
aStarFrom nf hf gf start =
  aStar (Set.singleton $ SearchState (hf start) start) Map.empty nf hf gf

aStar toVisit minCosts nf hf gf
  | Set.null toVisit = minCosts
  | gf currState = nextMinCosts
  | currCost >= minCost = aStar currToVisit minCosts nf hf gf
  | otherwise = aStar nextToVisit nextMinCosts nf hf gf
  where
    Just (SearchState currCostAndH currState, currToVisit) = Set.minView toVisit
    currCost = currCostAndH - hf currState
    minCost = Map.findWithDefault (currCost + 1) currState minCosts
    nextMinCosts = Map.insert currState currCost minCosts
    currNeighbors = nf currState
    makeNeighborState n = SearchState (currCost + hf n + 1) n
    neighborStates = Set.map makeNeighborState currNeighbors
    nextToVisit = currToVisit `Set.union` neighborStates

costMap board =
  let shelters = tilesWhere (== 'S') board
      valid = Set.fromList $ tilesWhere (/= '#') board
      neighbors coord = Set.filter (`elem` valid) $ Set.map (addCoord coord) dirs
      costFromShelter s = aStarFrom neighbors (\_ -> 0) (\_ -> False) s
   in Map.unions $ map costFromShelter shelters

individualCost board = sum $ map (costMap board Map.!) $ tilesWhere (== '@') board

tryMoveAll valid coords dir =
  let testCoords = map (addCoord dir) coords
   in zipWith (\t c -> if t `elem` valid then t else c) testCoords coords

sharedCost board =
  let robots = tilesWhere (== '@') board
      valid = Set.fromList $ tilesWhere (/= '#') board
      neighbors coords = Set.filter (/= coords) $ Set.map (tryMoveAll valid coords) dirs
      costs = costMap board
      heuristic coords = toInteger $ maximum $ map (costs Map.!) coords
      shelters = Set.fromList $ tilesWhere (== 'S') board
      goal coords = all (`elem` shelters) coords
      scosts = aStarFrom neighbors heuristic goal robots
   in scosts Map.! (Set.toList shelters)

main = do
  input <- readFile "input.txt"
  let boards = splitOn [""] $ lines input

  let individual = map individualCost boards
  putStrLn $ "Part 1: " ++ show (product individual)

  let shared = map sharedCost boards
  putStrLn $ "Part 2: " ++ show (product shared)