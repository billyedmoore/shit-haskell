module Main where

import P5CompleteLib

sumStack :: Stack Int -> Int
sumStack EmptyS      = 0
sumStack (TopS x xs) = x + sumStack xs

main :: IO ()
main = do
  let s = pushStack 10 (pushStack 20 (pushStack 30 emptyStack))
  print (sumStack s)
  print (sumStack emptyStack)
