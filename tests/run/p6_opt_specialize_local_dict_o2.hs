module Main where

{-# SPECIALIZE dot :: [Int] -> [Int] -> Int #-}
{-# SPECIALIZE dot :: [Double] -> [Double] -> Double #-}
dot :: Num a => [a] -> [a] -> a
dot xs ys = sum (zipWith (*) xs ys)

main :: IO ()
main = do
  print (dot [1..20 :: Int] [20,19..1])
  print (dot [1.5, 2.5, 3.5 :: Double] [2.0, 4.0, 6.0])
  print (dot [1..10 :: Integer] [1..10])
