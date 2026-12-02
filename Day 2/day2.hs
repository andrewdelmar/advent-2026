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

  -- The ideal order for part 2 is fixed.
  -- But, elements may be missing from the program.
  let inProg = filter (`elem` prog) "rvbgyo"
      groupDist = 6 * ((length prog) - (length inProg))
      nonGroupDist = sum $ zipWith dist ('r' : inProg) (inProg)
  putStrLn $ "Part 2: " ++ (show (groupDist + nonGroupDist))