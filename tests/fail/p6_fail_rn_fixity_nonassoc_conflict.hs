module Main where
infix 6 ===
(===) :: Int -> Int -> Int
x === y = x + y
main :: IO ()
main = print (1 === 2 === 3)
