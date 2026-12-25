{-# LANGUAGE BangPatterns, StrictData #-}
module Main where

import Control.Exception (ErrorCall (..), evaluate, throw, try)

data Mixed = Mixed
  { mStrict :: !Int
  , mLazy   :: ~Int
  , mTag    :: !String
  } deriving Show

bangAdd :: Int -> Int -> Int
bangAdd !a !b = a + b

lazySecond :: Int -> Int -> Int
lazySecond !a ~b = if a > 0 then a * 2 else b

testCatch :: IO a -> IO String
testCatch act = do
  r <- try act
  case r of
    Left (ErrorCall msg) -> pure ("caught:" ++ msg)
    Right _              -> pure "ok"

main :: IO ()
main = do
  -- Lazy ~ field does not force bottom on construction
  let m1 = Mixed 10 (throw (ErrorCall "lazy-boom")) "ok"
  print (mStrict m1, mTag m1)

  -- Explicit ! field forces bottom on construction
  r1 <- testCatch (evaluate (Mixed (throw (ErrorCall "strict-boom")) 5 "x"))
  putStrLn r1

  -- BangPatterns on function arguments
  r2 <- testCatch (evaluate (bangAdd (throw (ErrorCall "arg1-boom")) 1))
  putStrLn r2
  print (lazySecond 7 (throw (ErrorCall "unused-second")))
  print (lazySecond 0 99)

  -- Local bang let binding vs lazy let binding
  let !x = 3 + 4 :: Int
      ~y = throw (ErrorCall "never-used") :: Int
  print (x, seq x (x * 6))
  let _ = y
  putStrLn "done"
