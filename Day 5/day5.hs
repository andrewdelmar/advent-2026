import Data.Set qualified as Set
import Numeric (showOct)

replace these with text =
  map (\a -> if a `elem` these then with else a) text

press display [num] = read $ show display ++ [num]
press display ('*' : num) = display * read num
press display ('/' : num) = display `div` read num
press display [a, '-', '>', b] = read $ replace [a] b $ show display
press display "oct" = read $ showOct display ""
press display "bksp" = read $ '0' : (init $ show display)

parseButtons = Set.fromList . words . replace "[]" ' '

pushIter buttons displays =
  let pressForAll button =
        Set.map (\display -> press display button) displays
   in Set.unions $ Set.map pressForAll buttons

limitedPushIter buttons displays =
  Set.filter ((<= 4) . length . show) $ pushIter buttons displays

iterTillStable func acc
  | acc == next = acc
  | otherwise = iterTillStable func next
  where
    next = func acc

main = do
  input <- readFile "input.txt"
  let buttons = parseButtons input

  let pressed = iterate (pushIter buttons) (Set.singleton 0)
      firstThree = sum $ Set.unions $ take 4 pressed
  putStrLn $ "Part 1: " ++ show firstThree

  let stable = iterTillStable (limitedPushIter buttons) (Set.singleton 0)
      allNums = sum stable
  putStrLn $ "Part 2: " ++ show allNums
