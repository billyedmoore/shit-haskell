{-# LANGUAGE LinearTypes #-}
module Main where

data Rec a b = Rec { r1 :: a, r2 :: b }

badSel :: Rec a b %1 -> a
badSel r = r1 r

main :: IO ()
main = print (badSel (Rec (1 :: Int) True))
