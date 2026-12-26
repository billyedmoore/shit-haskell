{-# LANGUAGE TypeFamilies #-}
module Main where
data family D (a :: * -> *)
data instance D Int = D1
main :: IO ()
main = pure ()
