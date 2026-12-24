{-# LANGUAGE LinearTypes, GADTs, DataKinds, TypeFamilies, TypeApplications, ScopedTypeVariables, TypeOperators #-}
module Main where

import Data.Type.Equality ((:~:)(..))
import GHC.Types (Multiplicity(..))

-- Blocker #1 positive cases: let/where %1 inside unrestricted functions
okAlias :: Int -> Int
okAlias x = let %1 y = x; z = y in z

okWhere :: Int -> Int
okWhere x = z
  where
    %1 y = x
    z = y

okSigned :: Int -> Int
okSigned x =
  let %1 y = x
      f :: () -> Int
      f () = y
  in f ()

okPolyLet :: forall m a. a %m -> a
okPolyLet x = let %m y = x in y

-- Blocker #2 positive cases: ($) with linear arrows in spine[0] and nested ($)
g :: Int %1 -> Int -> (Int, Int)
g x y = (x, y)

okDollar1 :: (Int, Int)
okDollar1 = g 1 $ 2

f :: Int -> a %1 -> (Int, a)
f n x = (n, x)

okDollar2 :: a %1 -> (Int, a)
okDollar2 y = (f $ 0) y

-- Blocker #3 positive cases: type-family matching ARROW <-> FUN 'Many
type family MultOf f :: Multiplicity where
  MultOf (a %m -> b) = m

multOfArrow :: MultOf (Int -> Int) :~: 'Many
multOfArrow = Refl

type family OpenNonOverlap a
type instance OpenNonOverlap (a -> b) = Int
type instance OpenNonOverlap (a %1 -> b) = Bool

openMany :: OpenNonOverlap (Int -> Int) -> Int
openMany x = x

openOne :: OpenNonOverlap (Int %1 -> Int) -> Bool
openOne x = x

-- Suggestion: VTA instantiation on multiplicity-polymorphic GADT constructor
data MBox m a where
  MBox :: a %m -> MBox m a

okMBox :: a %1 -> MBox 'One a
okMBox = MBox @_ @'One

-- Suggestion: Linear GADT newtype is accepted
newtype LinearNT a where
  LinearNT :: a %1 -> LinearNT a

unLinearNT :: LinearNT a %1 -> a
unLinearNT (LinearNT x) = x

main :: IO ()
main = do
  print (okAlias 10)
  print (okWhere 20)
  print (okSigned 30)
  print (okPolyLet (40 :: Int))
  print okDollar1
  print (okDollar2 (50 :: Int))
  case multOfArrow of Refl -> putStrLn "Refl"
  print (openMany 60)
  print (openOne True)
  case okMBox (70 :: Int) of MBox n -> print n
  print (unLinearNT (LinearNT (80 :: Int)))
