import Data.Char (isAlpha)

dist a b =
  let rainbow = cycle "roygbv"
      fromA = dropWhile (/= a) rainbow
      toB = takeWhile (/= b) $ drop 1 fromA
   in 1 + length toB

main = do
  input <- readFile "input.txt"
  let prog = filter isAlpha input

  let progDist = sum $ zipWith dist ('r' : prog) (prog)
  putStrLn $ "Part 1: " ++ (show progDist)

  let bestOrder = "rvbgyo" -- The optimal order for programs is fixed.
  let inProg = filter (`elem` prog) bestOrder -- We can't guarantee every element is the program.
  let groupDist = 6 * ((length prog) - (length inProg))
  let nonGroupDist = sum $ zipWith dist ('r' : inProg) (inProg)
  putStrLn $ "Part 2: " ++ (show (groupDist + nonGroupDist))