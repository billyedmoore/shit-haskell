{-# LANGUAGE DataKinds, FlexibleInstances, MultiParamTypeClasses, OverloadedLabels, OverloadedLists, OverloadedStrings, ScopedTypeVariables, TypeFamilies #-}
module Main where
import Data.Proxy (Proxy(..))
import Data.String (IsString(..))
import GHC.Exts (IsList(..))
import GHC.OverloadedLabels (IsLabel(..))
import GHC.TypeLits (KnownSymbol, symbolVal)

newtype Bag a = Bag [a] deriving (Eq, Show)
instance IsList (Bag a) where
  type Item (Bag a) = a
  fromList = Bag
  toList (Bag xs) = xs

newtype Tag = Tag String deriving (Eq, Show)
instance IsString Tag where
  fromString s = Tag ("<" ++ s ++ ">")

instance KnownSymbol s => IsLabel s Tag where
  fromLabel = Tag ("#" ++ symbolVal (Proxy :: Proxy s))

sumBag :: Bag Int -> Int
sumBag [] = 0
sumBag [x] = x
sumBag [x, y] = x + y
sumBag (Bag xs) = sum xs

main :: IO ()
main = do
  let b :: Bag Int
      b = [10, 20, 30]
      t1 :: Tag
      t1 = "hello"
      t2 :: Tag
      t2 = #world
  print (b, sumBag [], sumBag [7], sumBag [3, 4], sumBag b)
  print (t1, t2)
