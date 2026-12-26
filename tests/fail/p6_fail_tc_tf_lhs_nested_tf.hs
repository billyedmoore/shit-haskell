{-# LANGUAGE TypeFamilies #-}
module Main where
type family G a
type instance G Int = Bool
type family F a
type instance F (G Int) = Char
main :: IO ()
main = pure ()
