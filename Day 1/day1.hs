import Data.List (group, sort, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)

main = do
  input <- readFile "input.txt"
  let nums = map read $ lines $ input
      grouped = group $ sort nums
      byLen = mapMaybe listToMaybe $ sortOn length grouped
      top = product $ take 3 $ reverse byLen
      bottom = product $ take 3 byLen
  putStrLn $ "Part1: " ++ (show $ top)
  putStrLn $ "Part2: " ++ (show $ bottom)