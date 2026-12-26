{-# LANGUAGE TypeFamilies #-}
module Main where
data family DF a
data instance DF Int = A Int
data instance DF Int = B Int
main :: IO ()
main = pure ()
