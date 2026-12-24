{-# LANGUAGE PatternSynonyms #-}
module Main where

data Rec = RA Int Bool | RB

pattern PA :: Int -> Rec
pattern PA { px } = RA px True

updPatsyn :: Rec -> Rec
updPatsyn r = r { px = 77 }

main :: IO ()
main = case updPatsyn (RA 1 True) of
  RA x y -> print (x, y)
  RB -> print (0 :: Int, False)
