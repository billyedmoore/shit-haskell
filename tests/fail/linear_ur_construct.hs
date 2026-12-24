{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE GADTs #-}
module Main where

data Ur a where
  Ur :: a -> Ur a

mkUr :: a %1 -> Ur a
mkUr x = Ur x

main :: IO ()
main = case mkUr (1 :: Int) of Ur n -> print n
