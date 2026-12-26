{-# LANGUAGE ScopedTypeVariables #-}
module Main where

-- Polymorphic recursion on nested datatype
data Nest a = NilN | ConsN a (Nest (a, a)) deriving Show

sizeNest :: Nest a -> Int
sizeNest NilN = 0
sizeNest (ConsN _ rest) = 1 + 2 * sizeNest rest

mapNest :: (a -> b) -> Nest a -> Nest b
mapNest _ NilN = NilN
mapNest f (ConsN x rest) = ConsN (f x) (mapNest (\(a, b) -> (f a, f b)) rest)

sumNest :: Num a => Nest a -> a
sumNest NilN = 0
sumNest (ConsN x rest) = x + sumNest (mapNest (uncurry (+)) rest)

-- 4-way mutual recursion
fA, fB, fC, fD :: Int -> Int
fA 0 = 1
fA n = n + fB (n - 1)
fB 0 = 2
fB n = 2 * n + fC (n - 1)
fC 0 = 3
fC n = 3 * n + fD (n - 1)
fD 0 = 4
fD n = 4 * n + fA (n - 1)

-- Local polymorphic let bindings used at multiple dictionaries
localPoly :: (String, String, String, String)
localPoly =
  let showTwice :: Show a => a -> String
      showTwice x = show x ++ ":" ++ show x
      dup :: a -> (a, a)
      dup x = (x, x)
  in (showTwice (dup (1 :: Int)), showTwice (dup True), showTwice (dup 'k'), showTwice (dup "ab"))

main :: IO ()
main = do
  let n = ConsN (1 :: Int) (ConsN (2, 3) (ConsN ((4, 5), (6, 7)) NilN))
  print (sizeNest n, sumNest n)
  print (mapNest (* 10) n)
  print (map fA [0..10])
  print localPoly
