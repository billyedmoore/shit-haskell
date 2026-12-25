{-# LANGUAGE OverloadedLists, OverloadedStrings, TypeFamilies #-}
module Main where

import Data.String (IsString (..))
import GHC.Exts (IsList (..))

newtype Tag = Tag String deriving (Eq, Show)

instance IsString Tag where
  fromString s = Tag ("#" ++ s)

newtype Bag a = Bag [a] deriving (Eq, Show)

instance IsList (Bag a) where
  type Item (Bag a) = a
  fromList = Bag
  toList (Bag xs) = xs

newtype KV = KV [(String, Int)] deriving (Eq, Show)

instance IsList KV where
  type Item KV = (String, Int)
  fromList = KV
  toList (KV xs) = xs

lookupKV :: String -> KV -> Maybe Int
lookupKV k (KV xs) = lookup k xs

main :: IO ()
main = do
  let t1 = "haskell" :: Tag
      t2 = "" :: Tag
      b1 = [10, 20, 30 :: Int] :: Bag Int
      b2 = ["alpha", "beta"] :: Bag Tag
      kv = [("x", 1), ("y", 2), ("z", 3)] :: KV
  print (t1, t2)
  print (b1, toList b1)
  print b2
  print (kv, lookupKV "y" kv, lookupKV "w" kv)
  -- Pattern matching with OverloadedLists
  case b1 of
    [a, b, c] -> print (a + b + c)
    _         -> putStrLn "mismatch"
