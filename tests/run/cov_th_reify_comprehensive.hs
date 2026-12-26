{-# LANGUAGE TemplateHaskell, TypeFamilies, FlexibleInstances #-}
module Main where

import THHelpers

data MyADT = C1 Int | C2 { fieldA :: String, fieldB :: Bool } | C3
newtype MyNT = MyNT Int

type family OpenF a
type instance OpenF Int = Bool
type instance OpenF Char = String

type family ClosedF a where
  ClosedF Int = Bool
  ClosedF a   = Char

data family DFam a
data instance DFam Int = DFInt Int

infixr 7 ***!
(***!) :: Int -> Int -> Int
a ***! b = a * b + 1

$(pure [])

main :: IO ()
main = do
  putStrLn $(describeName ''MyADT)
  putStrLn $(describeName ''MyNT)
  putStrLn $(describeName ''ImportedCls)
  putStrLn $(describeName ''OpenF)
  putStrLn $(describeName ''ClosedF)
  putStrLn $(describeName ''DFam)
  putStrLn $(checkFixity '(***!))
  print ($(checkIsInst ''ImportedCls [t| Int |]), $(checkIsInst ''ImportedCls [t| Double |]))
  let x = 100 :: Int
  print ($(hygienicDouble [| x |]) 23)
