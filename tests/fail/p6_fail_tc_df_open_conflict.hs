{-# LANGUAGE TypeFamilies #-}
module Main where
data family D a
data instance D Int = D1 Int
data instance D Int = D2 Bool
main :: IO ()
main = pure ()
