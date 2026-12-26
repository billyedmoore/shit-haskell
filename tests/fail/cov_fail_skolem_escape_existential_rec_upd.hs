{-# LANGUAGE GADTs #-}
module Main where
data ExRec where
  ExRec :: { ex1 :: a, ex2 :: a } -> ExRec
bad :: ExRec -> ExRec
bad r = r { ex1 = True }
main :: IO ()
main = pure ()
