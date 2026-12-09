import Data.List (findIndex)
import Data.Maybe (fromJust)

validProg [] (i : is) = True
validProg (b : bs) (i : is)
  | b == '?' = validProg bs (is ++ [i])
  | i == '?' = validProg bs (is ++ [b])
  | i == b = validProg bs (is ++ [i])
  | otherwise = False

smallestValidProg barcode =
  let progs = [replicate s '?' | s <- [1 ..]]
      i = findIndex (validProg barcode) progs
   in fromJust i + 1

main = do
  input <- readFile "input.txt"
  let codes = lines input
      cost = map smallestValidProg codes
  putStrLn $ "Part 1: " ++ (show $ sum cost)

  let bigCode = concat codes
      bigCost = smallestValidProg bigCode
  putStrLn $ "Part 2: " ++ (show bigCost)