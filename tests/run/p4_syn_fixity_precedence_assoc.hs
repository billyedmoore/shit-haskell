module Main where

infixl 6 `op`
op :: Int -> Int -> Int
op a b = a * 10 + b

infixr 7 ***
(***) :: Int -> Int -> Int
a *** b = a + b * 2

infix 4 ===
(===) :: Int -> Int -> Bool
a === b = a == b

localShadow :: Int
localShadow = 1 `op` 2 `op` 3
  where
    infixr 6 `op`
    op a b = a * 10 + b

main :: IO ()
main = do
  print (1 `op` 2 `op` 3)
  print localShadow
  print (1 *** 2 *** 3)
  print (-2 ^ (4 :: Int))
  print ((2 + 3) === 5)
