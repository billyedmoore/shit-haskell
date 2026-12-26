{-# LANGUAGE TypeFamilies #-}
module Main where
import TFBase
import TFInstA ()
import TFInstB ()

v1 :: F Int
v1 = "hello-tf"

v2 :: F Bool
v2 = [1, 2, 3]

main :: IO ()
main = print (v1, v2)
