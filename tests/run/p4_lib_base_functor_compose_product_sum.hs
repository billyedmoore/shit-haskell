module Main where

import Data.Functor.Compose
import Data.Functor.Const
import Data.Functor.Identity
import Data.Functor.Product
import Data.Functor.Sum

main :: IO ()
main = do
  let c = Compose [Just (1 :: Int), Nothing, Just 4]
      c2 = (+ 10) <$> c
      cApp = Compose [Just (+ 1), Just (* 10)] <*> Compose [Just 2, Nothing]
      p = Pair (Identity (3 :: Int)) [10, 20]
      p2 = (* 2) <$> p
      s1 = InL (Just (5 :: Int)) :: Sum Maybe [] Int
      s2 = InR [1, 2, 3] :: Sum Maybe [] Int
      k = Const ("tag" :: String) <*> Const ("!" :: String) :: Const String Int
  print (getCompose c2, getCompose cApp, foldr (+) 0 p2, foldr (+) 0 s1, foldr (+) 0 s2, getConst k, s1 < s2)
