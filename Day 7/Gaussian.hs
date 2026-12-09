module Gaussian
  ( Gaussable (..),
    Row (..),
    System (..),
    makeREF,
    solveFor,
  )
where

import Data.Foldable (find)
import Data.Map qualified as Map
import Data.Maybe (fromJust)
import Data.Set qualified as Set

-- A value that can be used in gaussian elimination.
class (Ord a, Eq a) => Gaussable a where
  -- Addition and subtraction.
  (~+), (~-) :: a -> a -> a
  a ~- b = a ~+ (negateg b)

  -- Negation.
  negateg :: a -> a

  -- Scalar multiplication and division.
  (~*), (~/) :: a -> Rational -> a
  a ~/ s = a ~* (1 / s)

-- A single row in a system of linear equations.
data Row g = Row {terms :: Map.Map String Rational, value :: g}
  deriving (Ord, Eq)

instance (Gaussable v) => Gaussable (Row v) where
  a ~+ b = removeZeroTerms $ Row (Map.unionWith (+) (terms a) (terms b)) (value a ~+ value b)
  negateg r = Row (Map.map negate $ terms r) (negateg $ value r)
  r ~* s = Row (Map.map (* s) (terms r)) (value r ~* s)

removeZeroTerms r = Row (Map.filter (/= 0) (terms r)) (value r)

-- A system of linear equations.
data System v = System (Set.Set (Row v))

-- A system of linear equations in row echelon form.
data REForm v = REForm (Map.Map String (Row v))

-- Find a row lead by term to use as a pivot and scale it so that term is 1.
normalizedPivotRow rows term =
  let containsTerm = Map.member term . terms
      row = fromJust $ find containsTerm rows
   in row ~/ ((terms row) Map.! term)

-- Remove term from this row if it exists by subtracting the pivot row.
removeTermWithPivot term pivot row
  | Just mul <- termLookup = row ~- (pivot ~* mul)
  | otherwise = row
  where
    termLookup = Map.lookup term $ terms row

-- Take a term from a System of equations and eliminate it.
-- Place a normalized pivot row led with that term in REForm.
pivot (System rows) (REForm refRows) term =
  let pivot = normalizedPivotRow rows term
      withoutPivotTerm = Set.map (removeTermWithPivot term pivot) rows
      hasTerms r = not $ Map.null $ terms r
      newRemaining = Set.filter hasTerms withoutPivotTerm
      newREFRows = Map.insert term pivot refRows
   in (System newRemaining, REForm newREFRows)

-- Pivot every term in a System of equations to fill a REForm.
pivotAll system@(System rows) reForm
  | Just term <- nextRemainingTerm =
      let (newSystem, newREForm) = pivot system reForm term
       in pivotAll newSystem newREForm
  | otherwise = reForm
  where
    minTermName row = fst $ Map.findMin $ terms row
    nextRemainingTerm = Set.lookupMin $ Set.map minTermName rows

-- Pivot every term in a System of equations until it's in REForm.
makeREF system = pivotAll system (REForm Map.empty)

-- Return a row in reduced row echelon form.
reduceRow row refRows
  | (_ : (nextTerm, mul) : _) <- Map.toList (terms row) =
      let nextTermRow = refRows Map.! nextTerm
          newRow = row ~- (nextTermRow ~* mul)
       in reduceRow newRow refRows
  | otherwise = row

-- Find a solution for a term in a System of equations.
solveFor term system =
  let REForm refRows = makeREF system
      rrefRow = reduceRow (refRows Map.! term) refRows
      (_, mul) = Map.findMin $ terms rrefRow
   in (value rrefRow) ~/ mul