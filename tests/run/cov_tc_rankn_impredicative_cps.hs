{-# LANGUAGE RankNTypes, ScopedTypeVariables, TypeApplications, AllowAmbiguousTypes #-}
module Main where

import Data.Proxy (Proxy(..))

-- Rank-2 CPS list
newtype CList a = CList { runCList :: forall r. (a -> r -> r) -> r -> r }

fromListC :: [a] -> CList a
fromListC xs = CList (\c n -> foldr c n xs)

toListC :: CList a -> [a]
toListC (CList f) = f (:) []

mapC :: (a -> b) -> CList a -> CList b
mapC g (CList f) = CList (\c n -> f (c . g) n)

-- Rank-3 combinator
rank3 :: ((forall a. a -> a) -> (Int, Bool)) -> (Int, Bool)
rank3 k = k id

-- Higher-rank record field
data Formatter = Formatter { fmt :: forall a. Show a => a -> String }

-- AllowAmbiguousTypes + TypeApplications + ScopedTypeVariables
class Tagged a where
  typeTag :: String

instance Tagged Int where typeTag = "INT"
instance Tagged Bool where typeTag = "BOOL"
instance Tagged a => Tagged [a] where typeTag = "[" ++ typeTag @a ++ "]"

pairTags :: forall a b. (Tagged a, Tagged b) => String
pairTags = typeTag @a ++ "+" ++ typeTag @b

main :: IO ()
main = do
  let cl = mapC (* 3) (fromListC [1..5 :: Int])
  print (toListC cl)
  print (rank3 (\f -> (f 42, f True)))
  let fm = Formatter { fmt = \x -> "<" ++ show x ++ ">" }
  print (fmt fm (7 :: Int), fmt fm False, fmt fm "abc")
  print (typeTag @[Int], pairTags @Bool @[Int])
  print (id @_ (99 :: Int))
