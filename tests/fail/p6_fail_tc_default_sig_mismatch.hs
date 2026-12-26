{-# LANGUAGE DefaultSignatures #-}
module Main where
class C a where
  meth :: a -> Int
  default meth :: Show a => a -> String
  meth = show
main :: IO ()
main = pure ()
