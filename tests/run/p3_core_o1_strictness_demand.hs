{-# LANGUAGE BangPatterns, StrictData, UnboxedTuples, MagicHash #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import GHC.Exts

-- Covers -O1 strictness analysis, worker-wrapper with unboxed tuples,
-- StrictData with explicit lazy (~) fields, bottom-branch demand, and
-- mutually recursive join loops.

data Box = Box { strictField :: Int, lazyField :: ~Int }

strictBranch :: Bool -> Int -> Int -> Int
strictBranch True  x _ = x + 1
strictBranch False _ y = error ("boom:" ++ show y)

unboxedLoop :: Int# -> Int# -> (# Int#, Int# #)
unboxedLoop 0# acc = (# acc, acc *# 2# #)
unboxedLoop n  acc = unboxedLoop (n -# 1#) (acc +# n)

evenOddSum :: Int -> (Int, Int)
evenOddSum n = goEven n 0 0
  where
    goEven 0 !e !o = (e, o)
    goEven !k !e !o = goOdd (k - 1) (e + k) o
    goOdd  0 !e !o = (e, o)
    goOdd  !k !e !o = goEven (k - 1) e (o + k)

main :: IO ()
main = do
  let b = Box 10 (error "lazy field should stay unevaluated")
  print (strictField b)
  print (strictBranch True 41 (error "unused"))
  r <- try (evaluate (strictBranch False 1 99)) :: IO (Either ErrorCall Int)
  print (case r of Left _ -> "caught"; Right _ -> "unexpected")
  case unboxedLoop 20# 0# of
    (# a, d #) -> print (I# a, I# d)
  print (evenOddSum 25)
