{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import Control.Exception (SomeException, evaluate, try)
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE countSplit3 #-}
countSplit3 :: IORef Int -> Int -> (Int, Int, Int)
countSplit3 ref n = unsafePerformIO $ do
  modifyIORef' ref (+ 1)
  pure (n, n + 1, n + 2)

{-# NOINLINE countPair #-}
countPair :: IORef Int -> Int -> (Int, Int)
countPair ref n = unsafePerformIO $ do
  modifyIORef' ref (+ 1)
  pure (n * 2, n * 3)

useAll3 :: IORef Int -> Int -> (Int, Int, Int)
useAll3 ref ~(countSplit3 ref -> (a, b, c)) = (a, b, c)

useNone3 :: IORef Int -> Int -> Int
useNone3 ref ~(countSplit3 ref -> (a, b, c)) = 99

useWild :: IORef Int -> Int -> Int
useWild ref ~(countSplit3 ref -> _) = 77

nestedLazy :: IORef Int -> IORef Int -> Int -> (Int, Int, Int)
nestedLazy r1 r2 ~(countPair r1 -> (a, ~(countPair r2 -> (b, c)))) = (a, b, c)

irrefFail :: Maybe (Int, Int) -> (Int, Int)
irrefFail ~(Just (a, b)) = (a, b)

main :: IO ()
main = do
  -- 1. All 3 variables forced: view runs exactly once (not 3 times).
  r1 <- newIORef 0
  let (a, b, c) = useAll3 r1 10
  print (a + b + c)
  print =<< readIORef r1

  -- 2. No variables forced: view runs 0 times.
  r2 <- newIORef 0
  print (useNone3 r2 10)
  print =<< readIORef r2

  -- 3. Zero-variable lazy pattern: view runs 0 times.
  r3 <- newIORef 0
  print (useWild r3 10)
  print =<< readIORef r3

  -- 4. Nested lazy view patterns: forcing only `a` runs r4 once, r5 zero times;
  --    then forcing `b` and `c` runs r5 once (still r4=1, r5=1).
  r4 <- newIORef 0
  r5 <- newIORef 0
  let (na, nb, nc) = nestedLazy r4 r5 5
  print na
  c4a <- readIORef r4
  c5a <- readIORef r5
  print (c4a, c5a)
  print (nb + nc)
  c4b <- readIORef r4
  c5b <- readIORef r5
  print (c4b, c5b)

  -- 5. Failing irrefutable pattern: lazy when unused, throws when forced.
  let (fa, _fb) = irrefFail Nothing
  putStrLn "lazy-ok"
  res <- try (evaluate fa) :: IO (Either SomeException Int)
  print (case res of Left _ -> "failed"; Right _ -> "ok")
