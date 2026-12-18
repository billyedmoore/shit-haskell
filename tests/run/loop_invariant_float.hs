{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Exception (ArithException (..), SomeException, evaluate, throw, try)
import qualified Data.Map.Strict as M

-- Loop-invariant calls inside local recursive functions are evaluated once
-- (hsc's loop float, as GHC's float-out); the results must not change.

collatz :: Int -> Int
collatz n0 = go n0 0
  where
    go 1 !acc = acc
    go n !acc = go (if even n then n `div` 2 else 3 * n + 1) (acc + 1)
{-# NOINLINE collatz #-}

safeDivE :: Int -> Int -> Either String Int
safeDivE _ 0 = Left "div by zero"
safeDivE a b = Right (a `div` b)
{-# NOINLINE safeDivE #-}

-- Case-scrutinised invariant call, both alternatives taken across calls.
sumInv :: Int -> Int -> Int -> Either String Int
sumInv iters a b = go iters 0
  where
    go 0 !acc = Right acc
    go !k !acc = case safeDivE a b of
      Left e -> Left e
      Right v -> go (k - 1) (acc + v + k)

-- Nested loops: the inner invariant depends on the outer loop variable only.
nested :: Int -> Int
nested n = outer 0 0
  where
    outer !i !acc
      | i >= n = acc
      | otherwise = outer (i + 1) (inner 0 acc)
      where
        inner !j !a
          | j >= n = a
          | otherwise = case lookupDefault i of
              Just c -> inner (j + 1) (a + c + j)
              Nothing -> inner (j + 1) a
    lookupDefault i = M.lookup (i `mod` 7) table
    table = M.fromList [(k, collatz (k + 3)) | k <- [0 .. 5]]

-- An invariant that throws: each iteration must see the same exception.
throwing :: Int -> IO [String]
throwing iters = go iters []
  where
    go 0 acc = pure (reverse acc)
    go k acc = do
      r <- try (evaluate (boom iters))
      let s = case r of
            Left e -> "caught: " ++ takeWhile (/= '\n') (show (e :: SomeException))
            Right v -> "value " ++ show v
      go (k - 1) (s : acc)
    boom m = if m > 0 then throw DivideByZero else m

divE :: Int -> Int -> Either String Int
divE a b = Right (a `div` b)
{-# NOINLINE divE #-}

-- The floated call itself throws: every iteration forces the shared thunk again.
throwingFloat :: Int -> IO [String]
throwingFloat d = go (3 :: Int) []
  where
    go 0 acc = pure acc
    go k acc = do
      r <- try (evaluate (case divE 100 d of Right v -> v; Left _ -> -1))
      go (k - 1) (either (\e -> show (e :: ArithException)) show r : acc)

-- A let-bound invariant used lazily on only some iterations.
lazyInv :: Int -> [Int] -> [Int]
lazyInv x = go
  where
    go [] = []
    go (y : ys) =
      let big = collatz x
       in if even y then (y + big) : go ys else y : go ys

main :: IO ()
main = do
  print (sumInv 10 100 7)
  print (sumInv 10 100 0)
  print (sumInv 0 100 0)
  print (nested 30)
  throwing 3 >>= mapM_ putStrLn
  throwingFloat 0 >>= print
  throwingFloat 5 >>= print
  print (lazyInv 27 [1 .. 10])
  print (take 3 (lazyInv undefined [1, 3, 5, 7]))
