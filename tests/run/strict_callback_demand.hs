{-# OPTIONS_GHC -O1 #-}
module Main where

-- A recursive helper captures a callback. Compiling the partial application must
-- preserve the demand of each callback that can reach it.
{-# NOINLINE walk #-}
walk :: (Int -> Int -> Int) -> Int -> Int -> Int
walk combine = go
  where
    go n x
      | n <= 0 = x
      | n == 1 = combine (go 0 x) n
      | otherwise = combine (go (n - 1) x) (x + 1)

{-# NOINLINE add #-}
add :: Int -> Int -> Int
add x y = x + y

{-# NOINLINE subtractOne #-}
subtractOne :: Int -> Int -> Int
subtractOne x y = x - y

{-# NOINLINE ignoreLeft #-}
ignoreLeft :: Int -> Int -> Int
ignoreLeft _ y = y

{-# NOINLINE ignoreRight #-}
ignoreRight :: Int -> Int -> Int
ignoreRight x _ = x

{-# NOINLINE runPartial #-}
runPartial :: (Int -> Int -> Int) -> Int
runPartial f = f 2 1

main :: IO ()
main = do
    print (walk add 3 2)
    print (walk subtractOne 3 2)
    print (walk ignoreLeft 1 undefined)
    print (runPartial (walk ignoreRight))
    print (ignoreRight 3 undefined)
