module Main where

main :: IO ()
main = do
  let s1 = sum [x * x | x <- [1..100 :: Int], even x]
      s2 = sum (take 50 (filter (\x -> x `mod` 3 == 0) (map (+ 1) [0 :: Int ..])))
      s3 = sum (zipWith (*) (map (+ 2) [1..20 :: Int]) (filter odd [1..40]))
      s4 = concatMap (\x -> [x, x * 10]) (take 6 [1 :: Int ..])
  print (s1, s2, s3)
  print s4
