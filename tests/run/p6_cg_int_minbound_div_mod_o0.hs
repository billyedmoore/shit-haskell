{-# LANGUAGE ScopedTypeVariables #-}
module Main where
import Control.Exception (ArithException, evaluate, try)
import Data.Int

chkArith :: forall a. Show a => a -> IO String
chkArith x = do
  r <- try (evaluate x) :: IO (Either ArithException a)
  pure (either (const "ARITH") show r)

main :: IO ()
main = do
  let mb = minBound :: Int
      mb8 = minBound :: Int8
      mb16 = minBound :: Int16
      mb32 = minBound :: Int32
      mb64 = minBound :: Int64
  print (mb `quot` 1, mb `rem` 1, mb `div` 1, mb `mod` 1)
  print (mb `quot` 2, mb `rem` 2, mb `div` 2, mb `mod` 2)
  print (mb `quot` (-2), mb `rem` (-2), mb `div` (-2), mb `mod` (-2))
  print (mb8 `quot` 2, mb16 `quot` 2, mb32 `quot` 2, mb64 `quot` 2)
  print ((-7 :: Int) `quot` 3, (-7 :: Int) `rem` 3, (-7 :: Int) `div` 3, (-7 :: Int) `mod` 3)
  print ((7 :: Int) `quot` (-3), (7 :: Int) `rem` (-3), (7 :: Int) `div` (-3), (7 :: Int) `mod` (-3))
  putStrLn =<< chkArith (mb `quot` (-1))
  putStrLn =<< chkArith (mb `div` (-1))
  putStrLn =<< chkArith ((1 :: Int) `quot` 0)
  putStrLn =<< chkArith ((1 :: Int) `rem` 0)
