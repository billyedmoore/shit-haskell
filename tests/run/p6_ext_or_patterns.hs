{-# LANGUAGE OrPatterns #-}
module Main where

data Tok = Plus | Minus | Star | Slash | Num Int deriving Show

classify :: Tok -> String
classify (Plus; Minus) = "addop"
classify (Star; Slash) = "mulop"
classify (Num 0; Num 1) = "unit-num"
classify (Num _) = "other-num"

pairCase :: (Bool, Int) -> Int
pairCase ((True, 0); (False, 1)) = 100
pairCase _ = 0

main :: IO ()
main = do
  print (map classify [Plus, Minus, Star, Slash, Num 0, Num 1, Num 5])
  print (map pairCase [(True, 0), (False, 1), (True, 1), (False, 0)])
