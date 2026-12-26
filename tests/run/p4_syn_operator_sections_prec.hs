{-# LANGUAGE TypeOperators #-}
module Main where

infixr 5 :+:
data a :+: b = a :+: b deriving Show

main :: IO ()
main = do
  print ((+ 3) 4, (10 -) 3, (subtract 3) 10, (* 2) 7, (2 ^) (5 :: Int))
  print ((+) 3 4, (:) 'a' "bc")
  let p :: Int :+: String :+: Bool
      p = 1 :+: "two" :+: True
  print p
  case p of
    a :+: b :+: c -> print (a, b, c)
