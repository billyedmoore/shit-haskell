module Main where

nestedLayout :: [Int] -> [Int]
nestedLayout xs = do
  x <- xs
  let y = case x of
            0 -> let a = 1; b = 2 in a + b
            n | n < 0 -> neg n
              | otherwise -> pos n
              where
                neg k = negate k * 10
                pos k = k * 2
  let { z = y + 1; w = z * 3 }
  return (case w `mod` 2 of { 0 -> w; _ -> w + 1 })
  where

guardedWhere :: Int -> Int -> Int
guardedWhere a b
  | a > b = diff + scale
  | a == b = zero
  | otherwise = negate diff + scale
  where
    diff = a - b
    scale = let s = 100 in s
    zero = 0

doWithLetIn :: Maybe Int
doWithLetIn = do
  x <- Just 10
  y <- let f n = n + 5 in Just (f x)
  let z = x + y
      w = z * 2
  pure (w - 1)

main :: IO ()
main = do
  print (nestedLayout [-2, 0, 1, 3, 4])
  print [guardedWhere a b | a <- [1..3], b <- [1..3]]
  print doWithLetIn
