{-# LANGUAGE LinearTypes, GADTs #-}
module Main where
data Ur a where
  Ur :: a -> Ur a
bad :: a %1 -> Ur a
bad x = Ur x
main :: IO ()
main = pure ()
