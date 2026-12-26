{-# LANGUAGE GADTs #-}
module Main where
data T a where
  TInt :: Int -> T Int
g x = let y = case x of TInt _ -> True in y
main :: IO ()
main = print (g (TInt 1))
