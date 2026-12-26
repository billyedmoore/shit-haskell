{-# LANGUAGE TupleSections #-}
module Main where

infixl 4 <+>
infixr 4 <:>
infixl 6 |+|
infixr 7 |*|
infix  5 ===

(<+>) :: Int -> Int -> Int
a <+> b = a * 10 + b

(<:>) :: Int -> [Int] -> [Int]
(<:>) = (:)

(|+|) :: Int -> Int -> Int
a |+| b = a + b * 2

(|*|) :: Int -> Int -> Int
a |*| b = a * b + 1

(===) :: Int -> Int -> Bool
a === b = a == b

infixr 8 `powAdd`
powAdd :: Int -> Int -> Int
powAdd a b = a ^ (2 :: Int) + b

main :: IO ()
main = do
  print (1 <+> 2 <+> 3)
  print (1 <:> 2 <:> [3])
  print (1 |+| 2 |*| 3 |+| 4)
  print ((1 |+| 2 |*| 3) === 15)
  print (2 `powAdd` 3 `powAdd` 1)
  print (- (2 :: Int) ^ (3 :: Int), (-2 :: Int) ^ (3 :: Int))
  print (map (|+| 5) [1, 2, 3], map (5 |+|) [1, 2, 3])
  print (map (subtract 3) [10, 20], map (3 -) [10, 20])
  let f = (, True, ) :: Int -> String -> (Int, Bool, String)
      g = (1, , 3, ) :: Char -> Bool -> (Int, Char, Int, Bool)
  print (f 42 "hi", g 'x' False)
  print (map (, "k") [1, 2, 3 :: Int])
