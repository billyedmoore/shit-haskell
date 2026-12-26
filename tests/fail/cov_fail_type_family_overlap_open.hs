{-# LANGUAGE TypeFamilies #-}
module Main where
type family OpenT a
type instance OpenT Int = Bool
type instance OpenT Int = Char
main :: IO ()
main = pure ()
