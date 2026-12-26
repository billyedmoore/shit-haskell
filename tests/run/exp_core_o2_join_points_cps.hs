module Main where

machine :: [Int] -> (Int, Int)
machine = goA 0 0
  where
    goA s c [] = (s, c)
    goA s c (x:xs)
      | x < 0     = goB (s - x) (c + 1) xs
      | even x    = goA (s + x * 2) (c + 1) xs
      | otherwise = goB (s + x) c xs

    goB s c [] = (s * 10, c)
    goB s c (x:xs)
      | x == 0    = goA s (c + 10) xs
      | otherwise = goB (s + x) (c + 1) xs

main :: IO ()
main = print (machine [2, 4, -3, 5, 0, 6, 1, 8, -2, 0, 10])
