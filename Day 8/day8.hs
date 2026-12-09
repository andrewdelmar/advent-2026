import Data.Foldable (find)
import Data.Maybe (fromJust)

triangle n = (n * (n + 1)) `div` 2

-- Root of the triangular formula, always rounding down.
triangleRoot i =
  -- There's no reason not to just use floats to estimate the root.
  -- But this is more fun.
  let triDeriv n = (n + 1) `div` 2
      newtons g
        | g <= 1 = 0
        | otherwise = g - (triangle g `div` triDeriv g)
      roots = iterate newtons (i `div` 2)
      root = roots !! 10 -- 10 iterations of newtons method is enough for anyone.
   in case compare (root * root) i of
        EQ -> root
        LT -> fromJust $ find (\r -> (triangle r == i || (triangle (r + 1)) > i)) [root ..]
        GT -> fromJust $ find (\r -> triangle r <= i) [root, root - 1 ..]

passwordChar seed i
  | i < seedLen = seed !! (fromIntegral i)
  | otherwise =
      let n = i - seedLen
          root = triangleRoot n
          chunkStart = triangle (root)
          offset = n - chunkStart
          sourceInd = 2 * root - offset
       in passwordChar seed sourceInd
  where
    seedLen = toInteger (length seed)

passwordAt seed start len = map (passwordChar seed) [start - 1 .. start + len - 2]

main = do
  input <- readFile "input.txt"
  let [seed, starts, lengths] = map (last . words) $ lines input
      start = read starts
      length = read lengths

  putStrLn $ "Part 1: " ++ passwordAt seed start length
  putStrLn $ "Part 2: " ++ (passwordAt seed (start + 100000000000000) length)
