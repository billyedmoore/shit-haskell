{-# LANGUAGE TemplateHaskell, RoleAnnotations #-}
module Main (main) where

import P5THLib

type role Boxed phantom nominal
data Boxed a b = Boxed b

infixl 7 `myOp`
myOp :: Int -> Int -> Int
myOp a b = a * b

$(setCounterDec 42)

main :: IO ()
main = do
  print $(readCounterExp)
  print (addedBySplice 3)
  print ($(callTopDeclHelper 5) :: Int)
  print $(emitHelperAndInspect ''Eq 'myOp ''Boxed)
  print (3 `myOp` 4)
