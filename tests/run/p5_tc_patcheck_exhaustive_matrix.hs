{-# LANGUAGE GADTs, EmptyCase, DataKinds, NegativeLiterals, OrPatterns, ViewPatterns #-}
module Main where

import Data.Void (Void)

data Tag = TInt | TBool

data G (t :: Tag) where
  GI :: Int -> G 'TInt
  GB :: Bool -> G 'TBool

data Nested (t :: Tag) where
  NWrap :: !(G t) -> Nested t

unInt :: Nested 'TInt -> Int
unInt (NWrap (GI n)) = n

absurdCase :: Void -> Int
absurdCase v = case v of {}

classifyLit :: Int -> String
classifyLit (-1; 0; 1) = "small"
classifyLit n
  | n > 1     = "pos"
  | otherwise = "neg"

viewSign :: Int -> String
viewSign (abs -> 0) = "zero"
viewSign _          = "nonzero"

main :: IO ()
main = do
  print (unInt (NWrap (GI 42)))
  print (map classifyLit [-5, -1, 0, 1, 7])
  putStrLn (viewSign (0 :: Int))
  print (const (99 :: Int) absurdCase)
