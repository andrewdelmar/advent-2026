import Data.IntSet qualified as Set
import Data.Map qualified as Map

parts line = splitAt 3 $ words line

parseCond ["if", "acc", "<", num] = (< (read num))
parseCond ["if", "acc", ">", num] = (> (read num))
parseCond [] = \_ -> True

parseAction ["acc", "+", num] = (+ (read num))
parseAction [num, "-", "acc"] = ((read num) -)

parseInst line =
  let (actionParts, condParts) = splitAt 3 $ drop 2 $ words line
      cond = parseCond condParts
      action = parseAction actionParts
   in \acc -> if cond acc then action acc else acc

-- A RangeBound indicated the beginning or end of a range, when paired with a 1 or -1 respectively.
data RangeBound = NegInf | Def Integer | PosInf
  deriving (Ord, Eq, Show)

parseBoundCond ["if", "acc", "<", num] = ((< Def split), Def split) where split = read num
parseBoundCond ["if", "acc", ">", num] = ((> Def split), Def split) where split = (read num) + 1
parseBoundCond [] = (\_ -> True, PosInf)

addToBound ((Def r), d) num = (Def (r + num), d)
addToBound (inf, d) num = (inf, d)

subBoundFrom _ (NegInf, d) = (PosInf, -d)
subBoundFrom num ((Def r), d) = (Def (num - r + 1), -d)
subBoundFrom _ (PosInf, d) = (NegInf, -d)

parseBoundAction ["acc", "+", num] = (`addToBound` (read num))
parseBoundAction [num, "-", "acc"] = ((read num) `subBoundFrom`)

addUnion = Map.unionWith (+)

addMap f = Map.fromListWith (+) . map f . Map.toList

filterKeys cond = Map.filterWithKey (\k _ -> cond k)

parseBoundInst line bounds =
  let (actionParts, condParts) = splitAt 3 $ drop 2 $ words line
      (cond, split) = parseBoundCond condParts
      action = parseBoundAction actionParts
      inCond = repairAt split $ filterKeys cond bounds
      outCond = repairAt split $ filterKeys (not . cond) bounds
   in Map.filter (/= 0) (addMap action inCond `addUnion` outCond)

repairAt split bounds =
  let amount = residualDepth bounds
   in Map.singleton split (-amount) `addUnion` bounds

residualDepth = Map.foldl (+) 0

numInputsAt goal = residualDepth . filterKeys (<= goal)

main = do
  input <- readFile "input.txt"
  let funcs = map parseInst $ lines input
      acc = foldl (\acc func -> func acc) 2026 funcs
  putStrLn $ "Part 1: " ++ (show acc)

  let boundFuncs = map parseBoundInst $ lines input
      inputRange = Map.fromList [(NegInf, 1), (PosInf, -1)]
      outputRange = foldl (\acc func -> func acc) inputRange boundFuncs
      numInputs = numInputsAt (Def 2026) outputRange
  putStrLn $ "Part 2: " ++ (show numInputs)
