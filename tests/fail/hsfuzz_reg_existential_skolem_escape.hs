{-# LANGUAGE ExistentialQuantification #-}
module Main where

data Ex = forall a. MkEx a

bad (MkEx x) = x

main :: IO ()
main = case bad (MkEx (1 :: Int)) of
  _ -> putStrLn "should not compile"
