module Main where

{-# NOINLINE [1] doubleAll #-}
doubleAll :: [Int] -> [Int]
doubleAll = map (* 2)

{-# NOINLINE [1] incAll #-}
incAll :: [Int] -> [Int]
incAll = map (+ 1)

{-# INLINE [1] fused #-}
fused :: [Int] -> [Int]
fused xs = map (\x -> x * 2 + 1) xs

{-# RULES "inc/double" [~1] forall xs. incAll (doubleAll xs) = fused xs #-}

main :: IO ()
main = print (incAll (doubleAll [1..10]))
