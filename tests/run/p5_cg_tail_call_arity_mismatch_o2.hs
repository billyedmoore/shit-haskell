module Main where

{-# NOINLINE smallToBig #-}
smallToBig :: Int -> Int -> Int
smallToBig 0 acc = acc
smallToBig n acc = bigToMed (n - 1) acc 1 2 3 4 5 6 7 8 9

{-# NOINLINE bigToMed #-}
bigToMed :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
bigToMed 0 acc a b c d e f g h i = acc + a + b + c + d + e + f + g + h + i
bigToMed n acc a b c d e f g h i =
  medToSmall (n - 1) (acc + a + i) (b + c) (d + e + f) (g + h)

{-# NOINLINE medToSmall #-}
medToSmall :: Int -> Int -> Int -> Int -> Int -> Int
medToSmall 0 acc x y z = acc + x + y + z
medToSmall n acc x y z = smallToBig (n - 1) (acc + x + y + z)

{-# NOINLINE unknownTail #-}
unknownTail :: (Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int) -> Int -> Int
unknownTail f k = f k (k + 1) (k + 2) (k + 3) (k + 4) (k + 5) (k + 6) (k + 7)

{-# NOINLINE sum8 #-}
sum8 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
sum8 a b c d e f g h = a + b + c + d + e + f + g + h

main :: IO ()
main = do
  print [smallToBig k 0 | k <- [0..15]]
  print (unknownTail sum8 10)
