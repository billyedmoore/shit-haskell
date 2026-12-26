{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts

data UBox = UBox Int# Word# Double#

mkBox :: Int -> UBox
mkBox (I# n) = UBox (n +# 1#) (int2Word# (n *# 3#)) (int2Double# n *## 1.5##)

consume :: UBox -> (Int, Word, Double)
consume (UBox i w d) = (I# i, W# w, D# d)

main :: IO ()
main = print [consume (mkBox k) | k <- [0..10]]
