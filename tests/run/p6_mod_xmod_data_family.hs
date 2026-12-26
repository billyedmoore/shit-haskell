{-# LANGUAGE TypeFamilies #-}
module Main where
import DFBase
import DFInstA
import DFInstB

main :: IO ()
main = do
  let a :: DF Int
      a = DFInt 42 "ok"
      b :: DF Bool
      b = DFBool True
  print (a, b)
