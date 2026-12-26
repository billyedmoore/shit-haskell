{-# LANGUAGE LambdaCase #-}
module Main where

classify :: Maybe (Either Int Bool) -> String
classify = \case
  Nothing         -> "none"
  Just (Left n)
    | n < 0       -> "neg"
    | n == 0      -> "zero"
    | otherwise   -> "pos"
  Just (Right b)  -> if b then "yes" else "no"

pairOp :: Int -> Int -> Int
pairOp = \cases
  0 y -> y + 100
  x 0 -> x + 200
  x y
    | x > y -> x - y
    | otherwise -> x * y

main :: IO ()
main = do
  mapM_ (putStrLn . classify) [Nothing, Just (Left (-3)), Just (Left 0), Just (Left 9), Just (Right True), Just (Right False)]
  print [pairOp 0 5, pairOp 4 0, pairOp 9 3, pairOp 2 6]
