{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE UnicodeSyntax #-}
module Main where

import GHC.Exts (FUN, Multiplicity(..))

idL :: a %1 -> a
idL x = x

idFun :: FUN 'One a a
idFun x = x

composeL :: (b %1 -> c) -> (a %1 -> b) -> a %1 -> c
composeL f g x = f (g x)

swapL :: (a, b) %1 -> (b, a)
swapL (x, y) = (y, x)

tripleL :: a ⊸ b ⊸ c ⊸ (c, b, a)
tripleL x y z = (z, y, x)

-- Unannotated lambda applied directly to linear arg gets fresh mult meta.
directLam :: a %1 -> a
directLam x = (\y -> y) x

-- Higher-order unannotated lambda consuming linear arg via linear function.
hoLam :: a %1 -> a
hoLam x = (\g -> g x) idL

-- Tuple section with linear arguments.
tupleSecL :: a %1 -> b %1 -> (a, b)
tupleSecL x y = (x,) y

-- Left and right operator sections with linear list constructors.
consLeft :: a %1 -> [a] %1 -> [a]
consLeft x xs = (x :) xs

consRight :: a %1 -> [a] %1 -> [a]
consRight x xs = (: xs) x

-- Unification of FUN 'One with %1 -> and FUN 'Many with ->.
asFunOne :: (a %1 -> b) -> FUN 'One a b
asFunOne f = f

asFunMany :: (a -> b) -> FUN 'Many a b
asFunMany f = f

main :: IO ()
main = do
  print (idL (42 :: Int))
  print (idFun ("ok" :: String))
  print (composeL idL idFun (7 :: Int))
  print (swapL (1 :: Int, "a"))
  print (tripleL (1 :: Int) True 'z')
  print (directLam (10 :: Int))
  print (hoLam (20 :: Int))
  print (tupleSecL 'x' (3 :: Int))
  print (consLeft (1 :: Int) [2, 3])
  print (consRight (1 :: Int) [2, 3])
  print (asFunOne idL (9 :: Int))
  print (asFunMany (+ (1 :: Int)) 5)
