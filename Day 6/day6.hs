import Data.List (find)
import Data.List.Split (splitOneOf)
import Data.Map qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set

parse l =
  let (n : links) :: [Int] = map read $ splitOneOf "-," l
   in (n, Set.fromList links)

combineLinks = Map.unionWith Set.union

makeBiDir lights =
  let reverseLinks node links =
        Map.fromList [(l, Set.singleton node) | l <- Set.elems links]
      reversed = Map.elems $ Map.mapWithKey (reverseLinks) lights
   in foldl combineLinks lights reversed

removeWithLinks lights node =
  let withoutNode = Map.delete node lights
   in Map.map (Set.delete node) withoutNode

-- Remove any node with less than 4 connections (edges and corners).
peel lights =
  let edges = Map.keys $ Map.filter ((< 4) . Set.size) lights
   in foldl removeWithLinks lights edges

-- Remove all nodes on the edges until you're left with one.
peelToCenter lights
  | Map.size lights == 1 = listToMaybe $ Map.keys lights
  | otherwise = peelToCenter (peel lights)

-- Manhattan distance between a set of nodes and a target
distTo from to lights =
  let linked = Set.unions [lights Map.! l | l <- Set.elems from]
   in if to `Set.member` linked
        then 1
        else distTo linked to lights + 1

satisfiesDistEqn (targetX, targetY) (pinX, pinY) dist =
  (abs (targetX - pinX)) + (abs (targetY - pinY)) == dist

-- Returns True if the given coordinates represent a node that's
-- the correct distance from nodes 1 2 and 3.
satisfiesAllDistEqns coords dists target =
  let
   in all (\(pin, dist) -> satisfiesDistEqn target pin dist) $ zip coords dists

main = do
  input <- readFile "input.txt"
  let parsed = Map.fromList $ map parse $ lines input
      lights = makeBiDir parsed
      peeled = peelToCenter lights
  putStrLn $ "Part1: " ++ (show peeled)

  let pinned = [1, 2, 3]
      coords = [(47, 30), (29, 59), (56, 35)]
      dists = [distTo (Set.singleton t) 2026 lights | t <- pinned]
      targetCoords = [(x, y) | x <- [-100 .. 100], y <- [-100 .. 100]]
      validTarget = find (satisfiesAllDistEqns coords dists) targetCoords
  putStrLn $ "Part2: " ++ (show validTarget)