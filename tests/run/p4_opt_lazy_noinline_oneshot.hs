module Main where

import Control.Exception (ErrorCall(..), catch, evaluate)
import GHC.Exts (lazy, oneShot)
import GHC.Magic (noinline)

useLazy :: Bool -> Int -> Int
useLazy b x = if b then 10 else lazy x

{-# NOINLINE addOne #-}
addOne :: Int -> Int
addOne n = n + 1

applyOneShot :: (Int -> Int) -> Int -> Int
applyOneShot f = oneShot (\x -> f x * 2)

main :: IO ()
main = do
  r1 <- evaluate (useLazy True (error "must-not-fire"))
  r2 <- (evaluate (useLazy False (error "fires")) >> pure "ok")
          `catch` \(ErrorCall m) -> pure ("err:" ++ m)
  let r3 = noinline addOne 41
      r4 = map (applyOneShot (+ 3)) [1, 2, 3, 4]
  print (r1, r2, r3, r4)
