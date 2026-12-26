{-# LANGUAGE CPP #-}
module Main where

#define ADD(x, y) ((x) + (y))
#define MUL2(x) ((x) * 2)
#define FEATURE_A 1
#define LEVEL 3

val :: Int
#if LEVEL > 2 && defined(FEATURE_A)
val = ADD(MUL2(10), 5)
#elif LEVEL == 2
val = 999
#else
val = -1
#endif

#ifndef FEATURE_B
tag :: String
tag = "no-b"
#else
tag :: String
tag = "has-b"
#endif

#define STEP(acc, v) let acc = (v) in

main :: IO ()
main = do
  print (val, tag)
  let r = STEP(a, 3) STEP(b, ADD(a, 4)) MUL2(b)
  print r
  print (ADD(1, ADD(2, ADD(3, 4))))
