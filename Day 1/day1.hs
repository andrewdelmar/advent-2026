import Data.List (group, sort, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)

main = do
  input <- readFile "input.txt"
  let nums = map read $ lines $ input
      grouped = group $ sort nums
      byLen = mapMaybe listToMaybe $ sortOn length grouped
  putStrLn $ "Part1: " ++ (show $ product $ take 3 $ reverse byLen)
  putStrLn $ "Part2: " ++ (show $ product $ take 3 byLen)