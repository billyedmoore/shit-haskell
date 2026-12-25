{-# LANGUAGE BangPatterns #-}
module Main where

-- Deep mutual tail recursion (50,000 steps)
{-# NOINLINE mutualLoop #-}
mutualLoop :: Int -> Int
mutualLoop n = stepA n 0
  where
    stepA :: Int -> Int -> Int
    stepA 0 !acc = acc
    stepA !k !acc
      | k `mod` 3 == 0 = stepB (k - 1) (acc + 2)
      | otherwise      = stepC (k - 1) (acc + 1)

    stepB :: Int -> Int -> Int
    stepB 0 !acc = acc + 10
    stepB !k !acc = stepC (k - 1) (acc + (k `mod` 5))

    stepC :: Int -> Int -> Int
    stepC 0 !acc = acc + 20
    stepC !k !acc
      | even k    = stepA (k - 1) (acc + 3)
      | otherwise = stepB (k - 1) (acc - 1)

-- Multi-branch join point + case-of-case
{-# NOINLINE classifyAndScore #-}
classifyAndScore :: [Int] -> Int
classifyAndScore xs = go xs 0
  where
    go [] !acc = acc
    go (y : ys) !acc =
      let !tag =
            case y `mod` 4 of
              0 -> if y > 10 then Just (y * 2) else Just (y + 1)
              1 -> if y < 0  then Nothing else Just (y * 3)
              2 -> Just (negate y)
              _ -> if even (y `div` 4) then Just 7 else Nothing
      in case tag of
           Nothing -> go ys (acc - 1)
           Just v  -> go ys (acc + v)

main :: IO ()
main = do
  print (mutualLoop 50000)
  print (mutualLoop 50001)
  print (classifyAndScore [-20 .. 500])
