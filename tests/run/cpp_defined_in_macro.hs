{-# LANGUAGE CPP #-}
module Main where

#define FOLDABLE_IN_PRELUDE !defined(__NO_SUCH_COMPILER__)
#define PRESENT_FLAG 123
#define HAS_PRESENT defined(PRESENT_FLAG)

a :: Int
#if !(FOLDABLE_IN_PRELUDE)
a = 1
#else
a = 2
#endif

b :: Int
#if HAS_PRESENT && FOLDABLE_IN_PRELUDE
b = 10
#else
b = 20
#endif

c :: Int
#if !defined(PRESENT_FLAG) || !(HAS_PRESENT)
c = 100
#else
c = 200
#endif

main :: IO ()
main = print (a, b, c)
