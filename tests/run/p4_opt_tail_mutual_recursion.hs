{-# LANGUAGE BangPatterns #-}
module Main where

{-# NOINLINE sumDown #-}
sumDown :: Int -> Int -> Int
sumDown 0 !acc = acc
sumDown !n !acc = sumDown (n - 1) (acc + n)

{-# NOINLINE isEven #-}
isEven :: Int -> Bool
isEven 0 = True
isEven n = isOdd (n - 1)

{-# NOINLINE isOdd #-}
isOdd :: Int -> Bool
isOdd 0 = False
isOdd n = isEven (n - 1)

-- 3-way mutual tail recursion state machine
{-# NOINLINE stA #-}
stA :: Int -> Int -> Int
stA 0 !acc = acc
stA !n !acc = stB (n - 1) (acc + 1)

{-# NOINLINE stB #-}
stB :: Int -> Int -> Int
stB 0 !acc = acc
stB !n !acc = stC (n - 1) (acc + 2)

{-# NOINLINE stC #-}
stC :: Int -> Int -> Int
stC 0 !acc = acc
stC !n !acc = stA (n - 1) (acc + 3)

main :: IO ()
main = print (sumDown 200000 0, isEven 50000, isOdd 50000, stA 60000 0)
