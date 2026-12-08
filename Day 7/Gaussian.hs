module Gaussian where

import Data.Foldable (find)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set

-- A value that can be used in gaussian elimination.
class (Ord a, Eq a) => Gaussable a where
  gadd, gsub :: a -> a -> a
  gsub a b = gadd a (gneg b)
  gneg :: a -> a
  gmuls, gdivs :: a -> Rational -> a
  gdivs a s = gmuls a (1 / s)

data Row g = Row {terms :: Map.Map String Rational, value :: g}
  deriving (Ord, Eq)

instance (Gaussable v) => Gaussable (Row v) where
  gadd a b = removeZeroTerms $ Row (Map.unionWith (+) (terms a) (terms b)) (value a `gadd` value b)
  gneg r = Row (Map.map negate $ terms r) (gneg $ value r)
  gmuls r s = Row (Map.map (* s) (terms r)) (value r `gmuls` s)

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

data System v = System {remaining :: Set.Set (Row v), inREF :: Map.Map String (Row v)}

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