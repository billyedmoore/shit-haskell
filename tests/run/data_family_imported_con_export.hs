module Main where

import FamInst (Vec(BoolVec))

unBoolVec :: Vec Bool -> Int
unBoolVec (BoolVec n) = n

main :: IO ()
main = print (unBoolVec (BoolVec 42))
