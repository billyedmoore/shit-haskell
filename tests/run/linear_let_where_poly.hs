{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE DataKinds #-}
module Main where

import GHC.Exts (FUN, Multiplicity(..))

-- Local let / where / %1 / strict pattern bindings.
letPlain :: a %1 -> (a, Int)
letPlain x = let y = x in (y, 1)

wherePlain :: a %1 -> (a, Int)
wherePlain x = (y, 2)
  where y = x

letLinearAnnot :: a %1 -> (a, Int)
letLinearAnnot x = let %1 y = x in (y, 3)

letStrictPat :: (a, b) %1 -> (b, a)
letStrictPat p = let !(x, y) = p in (y, x)

letLinearStrictPat :: (a, b) %1 -> (b, a)
letLinearStrictPat p = let %1 !(x, y) = p in (y, x)

letSignedLinear :: a %1 -> a
letSignedLinear x =
  let g :: b %1 -> b
      g y = y
  in g x

-- Recursive non-annotated let: allowed on unrestricted args or when not capturing linear args.
repeatUnr :: a -> [a]
repeatUnr x = let xs = x : xs in xs

repeatNoCapture :: a %1 -> (a, [Int])
repeatNoCapture x = let xs = 1 : xs in (x, xs)

letJust :: a %1 -> Maybe a
letJust x = let y = Just x in y

letSignedJust :: forall a. a %1 -> Maybe a
letSignedJust x =
  let g :: () -> Maybe a
      g () = Just x
  in g ()

-- Capturing a linear variable in a lambda consumed linearly.
apply1 :: (() -> a) %1 -> a
apply1 f = f ()

captureLinear :: a %1 -> a
captureLinear x = apply1 (\_ -> x)

-- Multiplicity polymorphism.
applyPoly :: forall m a b. (a %m -> b) -> a %m -> b
applyPoly f x = f x

compPoly :: forall m a b c. (b %m -> c) -> (a %m -> b) -> a %m -> c
compPoly f g x = f (g x)

mapPoly :: forall m a b. (a %m -> b) -> [a] %m -> [b]
mapPoly _ []     = []
mapPoly f (x:xs) = f x : mapPoly f xs

applyFunPoly :: forall m a b. FUN m a b -> a %m -> b
applyFunPoly f x = f x

idL :: a %1 -> a
idL x = x

doubleM :: Int -> Int
doubleM x = x + x

main :: IO ()
main = do
  print (letPlain (10 :: Int))
  print (wherePlain (20 :: Int))
  print (letLinearAnnot (30 :: Int))
  print (letStrictPat (1 :: Int, "two"))
  print (letLinearStrictPat ('a', True))
  print (letSignedLinear (42 :: Int))
  print (take 3 (repeatUnr (7 :: Int)))
  case repeatNoCapture (7 :: Int) of (n, xs) -> print (n, take 3 xs)
  print (letJust (11 :: Int))
  print (letSignedJust (12 :: Int))
  print (captureLinear ("cap" :: String))
  print (applyPoly idL (5 :: Int))
  print (applyPoly doubleM 5)
  print (compPoly idL idL (8 :: Int))
  print (compPoly doubleM doubleM 3)
  print (mapPoly idL [1 :: Int, 2, 3])
  print (mapPoly doubleM [1, 2, 3])
  print (applyFunPoly idL (99 :: Int))
  print (applyFunPoly doubleM 4)
