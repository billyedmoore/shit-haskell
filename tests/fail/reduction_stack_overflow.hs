{-# LANGUAGE UndecidableInstances, FlexibleInstances #-}
module Main where

class Loop a where
  loop :: a -> Int

instance Loop [a] => Loop a where
  loop x = loop [x]

main :: IO ()
main = print (loop (1 :: Int))
