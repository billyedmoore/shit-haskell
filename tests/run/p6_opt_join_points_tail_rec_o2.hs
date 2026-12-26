module Main where

collatz :: Int -> Int
collatz n0 = go n0 0
  where
    go 1 steps = steps
    go n steps =
      let next = if even n then n `div` 2 else 3 * n + 1
      in go next (steps + 1)

main :: IO ()
main = print [collatz k | k <- [1..30]]
