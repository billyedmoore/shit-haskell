{-# LANGUAGE Arrows #-}
module Main where
import Control.Arrow

f :: ArrowChoice a => a (Int, Bool) Int
f = proc (x, flag) -> do
  y <- arr (+ 10) -< x
  if flag
    then arr (* 2) -< y
    else arr negate -< y

g :: ArrowLoop a => a Int [Int]
g = proc n -> do
  rec xs <- arr (\(k, ys) -> take k (1 : map (+ 2) ys)) -< (n, xs)
  returnA -< xs

main :: IO ()
main = do
  print (f (5, True), f (5, False))
  print (g 7)
