{-# LANGUAGE LinearTypes #-}
module Main where

data Rec a = Rec { r1 :: a }

badUpd :: Rec Int %1 -> Int %1 -> Rec Int
badUpd r x = r { r1 = x }

main :: IO ()
main = case badUpd (Rec 0) 1 of Rec n -> print n
