{-# LANGUAGE BlockArguments, TupleSections #-}
module Main where

applyPair :: (a -> b) -> a -> b
applyPair f x = f x

main :: IO ()
main = do
  let f = (1, , "hi", ) :: Bool -> Char -> (Int, Bool, String, Char)
  print (f True 'z')
  print (map (, True) [1, 2, 3 :: Int])
  print (applyPair (\x -> x * x + 1) (6 :: Int))
  print (applyPair (flip ($) (6 :: Int)) \x -> x * x + 1)
  x <- applyPair (\m -> fmap (+ 10) m) do
    let a = 5 :: Int
    pure (a * 3)
  print x
