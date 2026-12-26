{-# LANGUAGE BangPatterns #-}
module Main where

data Acc = Acc {-# UNPACK #-} !Int {-# UNPACK #-} !Int
  deriving (Show)

stepAcc :: Num a => a -> a -> a
stepAcc !x !y = x * 3 + y
{-# SPECIALIZE stepAcc :: Int -> Int -> Int #-}
{-# SPECIALIZE stepAcc :: Double -> Double -> Double #-}

runLoop :: Int -> Acc -> Acc
runLoop 0 !acc = acc
runLoop n (Acc a b) = runLoop (n - 1) (Acc (stepAcc a 1 `mod` 1000003) (b + n))
{-# NOINLINE runLoop #-}

main :: IO ()
main = do
  print (runLoop 1000 (Acc 1 0))
  print (stepAcc (2.5 :: Double) 1.25)
