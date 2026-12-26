{-# LANGUAGE ImpredicativeTypes, RankNTypes #-}
module Main where

fns :: [forall a. [a] -> [a]]
fns = [id, reverse, tail]

applyAll :: [forall a. [a] -> [a]] -> [b] -> [[b]]
applyAll fs xs = map (\g -> g xs) fs

main :: IO ()
main = do
  print (applyAll fns [1, 2, 3 :: Int])
  print (applyAll fns "abcd")
