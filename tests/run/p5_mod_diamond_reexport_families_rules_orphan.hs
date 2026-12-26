{-# LANGUAGE TypeFamilies, PatternSynonyms #-}
module Main (main) where

import P5Left
import P5Right

elemInt :: Elem Int
elemInt = "ok"

elemBool :: Elem Bool
elemBool = 42

main :: IO ()
main = do
  print (elemInt, elemBool)
  print (BoxInt 7, BoxTrue, BoxFalse)
  print (tagOf ([1, 2, 3] :: [Int]))
  print (swapP5 (10 :: Int, "hi"))
  print (fastDouble 21, leftSum [1..10], rewriteId 0, rewriteId 5)
