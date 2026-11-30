module Main where

data Callbacks = Callbacks { increment :: Int -> Int, constant :: Int -> Int }

{-# NOINLINE callbacks #-}
callbacks :: Callbacks
callbacks = Callbacks (+ 1) (const 7)

{-# NOINLINE walk #-}
walk :: (Int -> Int) -> Int -> Int -> Int
walk callback n x
  | n <= 0 = x
  | otherwise = 1 + callback (walk callback (n - 1) x)

main :: IO ()
main = do
  print (walk (increment callbacks) 3 10)
  print (walk (constant callbacks) 1 undefined)
