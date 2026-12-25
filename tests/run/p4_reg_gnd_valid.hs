{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving, MultiParamTypeClasses, FlexibleInstances #-}
module Main where

class Tag a where
  tagOf :: a -> Int
  tagName :: a -> String

instance Tag Int where
  tagOf n = n * 2
  tagName n = "int:" ++ show n

instance Tag String where
  tagOf = length
  tagName s = "str:" ++ s

newtype W = W Int
  deriving stock (Eq, Show)
  deriving newtype (Num, Tag)

newtype Box a = Box a
  deriving stock (Eq, Show)
  deriving newtype (Tag)

class Scale m a where
  scaleBy :: m -> a -> Int

instance Scale Int Int where
  scaleBy m x = m * x

instance Scale Int String where
  scaleBy m s = m * length s

newtype Qty = Qty Int
  deriving stock (Eq, Show)
  deriving newtype (Scale Int)

main :: IO ()
main = do
  let w = W 21
      b1 = Box (15 :: Int)
      b2 = Box "hello"
      q = Qty 7
  print (tagOf w, tagName w, w + W 4)
  print (tagOf b1, tagName b1)
  print (tagOf b2, tagName b2)
  print (scaleBy (3 :: Int) q)
