{-# LANGUAGE UnboxedTuples, UnboxedSums #-}
module Main where

mkSum2 :: Int -> (# Int | Bool #)
mkSum2 n
  | even n    = (# n `div` 2 | #)
  | otherwise = (# | n > 0 #)

elimSum2 :: (# Int | Bool #) -> String
elimSum2 (# n | #) = "L:" ++ show n
elimSum2 (# | b #) = "R:" ++ show b

mkSum3 :: Int -> (# Int | Bool | String #)
mkSum3 0 = (# 100 | | #)
mkSum3 1 = (# | True | #)
mkSum3 n = (# | | "other:" ++ show n #)

elimSum3 :: (# Int | Bool | String #) -> String
elimSum3 (# n | | #) = "A:" ++ show n
elimSum3 (# | b | #) = "B:" ++ show b
elimSum3 (# | | s #) = "C:" ++ s

divModU :: Int -> Int -> (# Int, Int #)
divModU a b = (# a `div` b, a `mod` b #)

main :: IO ()
main = do
  putStrLn (elimSum2 (mkSum2 14))
  putStrLn (elimSum2 (mkSum2 5))
  putStrLn (elimSum2 (mkSum2 (-3)))
  mapM_ (\n -> putStrLn (elimSum3 (mkSum3 n))) [0, 1, 7]
  case divModU 29 6 of
    (# q, r #) -> print (q, r)
