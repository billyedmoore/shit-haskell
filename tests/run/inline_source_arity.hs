-- Both partial calls expose the lambda to the phase-0 rule at their source arity.
module Main where

{-# NOINLINE combine #-}
combine :: Int -> Int -> Int
combine a b = a * 2 + b

{-# NOINLINE observe #-}
observe :: (Int -> Int -> Int -> Int) -> Int
observe _ = 1

{-# RULES "observe/lambda" [0] forall a.
    observe (\x y z -> combine (combine a x) (combine y z)) = 2 #-}

{-# INLINE [0] one #-}
one :: Int -> Int -> Int -> Int -> Int
one a = \x y z -> combine (combine a x) (combine y z)

{-# INLINE [0] zero #-}
zero :: Int -> Int -> Int -> Int -> Int
zero = id (\a x y z -> combine (combine a x) (combine y z))

main :: IO ()
main = print (observe (one 3), observe (zero 4))
