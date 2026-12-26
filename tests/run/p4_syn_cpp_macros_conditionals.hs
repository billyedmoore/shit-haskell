{-# LANGUAGE CPP #-}
module Main where

#define ADD(x, y) ((x) + (y))
#define FLAG_A 1

#ifdef FLAG_A
valA :: Int
valA = ADD(10, 20)
#else
valA :: Int
valA = 0
#endif

#undef FLAG_A

#if defined(FLAG_A)
valB :: Int
valB = 1
#elif __GLASGOW_HASKELL__ >= 900
valB :: Int
valB = 2
#else
valB :: Int
valB = 3
#endif

main :: IO ()
main = print (valA, valB, __LINE__ > (0 :: Int))
