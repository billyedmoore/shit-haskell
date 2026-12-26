{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Exception (ErrorCall(..), catch, evaluate)

data StrictPair = SP {-# UNPACK #-} !Int {-# UNPACK #-} !Int
  deriving (Eq, Show)

{-# NOINLINE sumPairs #-}
sumPairs :: Int -> StrictPair -> StrictPair
sumPairs 0 !acc = acc
sumPairs !n (SP !a !b) = sumPairs (n - 1) (SP (a + n) (b + n * 2))

{-# NOINLINE strictFirst #-}
strictFirst :: Int -> Int -> Int
strictFirst !x y = if x == 0 then 0 else x + y

main :: IO ()
main = do
  let res = sumPairs 1000 (SP 0 0)
  r1 <- evaluate (strictFirst 0 (error "unused-second"))
  r2 <- (evaluate (strictFirst (error "strict-first") 1) >> pure "ok")
          `catch` \(ErrorCall m) -> pure ("err:" ++ m)
  r3 <- (evaluate (SP (error "strict-field") 1) >> pure "ok")
          `catch` \(ErrorCall m) -> pure ("err:" ++ m)
  print (res, r1, r2, r3)
