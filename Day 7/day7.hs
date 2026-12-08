import Data.List (find, findIndex)
import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.Ratio ((%))
import Data.Set qualified as Set

-- A value that can be used in gaussian elimination.
class (Ord a, Eq a) => Gaussable a where
  gadd, gsub :: a -> a -> a
  gsub a b = gadd a (gneg b)
  gneg :: a -> a
  gmuls, gdivs :: a -> Rational -> a
  gdivs a s = gmuls a (1 / s)

data Coord = Coord {x :: Rational, y :: Rational}
  deriving (Ord, Eq)

instance Gaussable Coord where
  gadd a b = Coord (x a + x b) (y a + y b)
  gneg c = Coord (-x c) (-y c)
  gmuls c s = Coord (x c * s) (y c * s)

instance Show Coord where
  show c = show (round $ x c) ++ "," ++ show (round $ y c)

parseCoord c = Coord (ai % 1) (bi % 1)
  where
    [a, b] = splitOn "," $ filter (/= '+') c
    (ai, bi) = (read a, read b)

data Row = Row {terms :: Map.Map String Rational, value :: Coord}
  deriving (Ord, Eq)

instance Gaussable Row where
  gadd a b = removeZeroTerms $ Row (Map.unionWith (+) (terms a) (terms b)) (value a `gadd` value b)
  gneg r = Row (Map.map negate $ terms r) (gneg $ value r)
  gmuls r s = Row (Map.map (* s) (terms r)) (value r `gmuls` s)

parseRow line =
  let (node : parts) = words line
   in case parts of
        ["is", "at", coord] -> Row (Map.singleton node (1)) (parseCoord coord)
        ["is", offset, "from", other] ->
          Row (Map.fromList [(node, 1), (other, -1)]) (parseCoord offset)
        ["is", "between", a, "and", b] ->
          Row (Map.fromList [(node, 1), (a, -1 % 2), (b, -1 % 2)]) (Coord 0 0)

removeZeroTerms r = Row (Map.filter (/= 0) (terms r)) (value r)

termNames r = Map.keysSet $ terms r

containsTerm term r = Map.member term (terms r)

normalizeTerm term r =
  let mul = (terms r) Map.! term
   in r `gdivs` mul

removeTermWithPivot term pivot row
  | Just mul <- termLookup = row `gsub` (pivot `gmuls` mul)
  | otherwise = row
  where
    termLookup = Map.lookup term $ terms row

data System = System {remaining :: Set.Set Row, inREF :: Map.Map String Row}

findPivotRow rows term = normalizeTerm term $ fromJust $ find (containsTerm term) rows

pivot system term =
  let pivot = findPivotRow (remaining system) term
      withoutPivotTerm = Set.map (removeTermWithPivot term pivot) (remaining system)
      hasTerms r = not $ Map.null $ terms r
      newRemaining = Set.filter hasTerms withoutPivotTerm
      newInREF = Map.insert term pivot (inREF system)
   in System newRemaining newInREF

makeREF system
  | Just term <- nextRemainingTerm = makeREF (pivot system term)
  | otherwise = system
  where
    remainingTerms = Set.unions $ Set.map termNames (remaining system)
    nextRemainingTerm = Set.lookupMin $ remainingTerms

reduceRow term row refRows
  | Just (nextTerm, mul) <- nextOtherTerm =
      let newRow = row `gsub` ((refRows Map.! nextTerm) `gmuls` mul)
       in reduceRow term newRow refRows
  | otherwise = row
  where
    nextOtherTerm = Map.lookupMin $ Map.delete term (terms row)

solveFor term system =
  let refRows = inREF (makeREF system)
      reducedRow = reduceRow term (refRows Map.! term) refRows
      (_, mul) = Map.findMin $ terms reducedRow
   in (value reducedRow) `gdivs` mul

main = do
  input <- readFile "input.txt"
  let rows = Set.fromList $ map parseRow $ lines input
      system = System rows Map.empty
      ref = makeREF system
  putStrLn $ "Part1: " ++ (show $ solveFor "SHOVEL" ref)
  putStrLn $ "Part2: " ++ (show $ solveFor "X" ref)