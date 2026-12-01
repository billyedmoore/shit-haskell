-- Partial calls expose the returned lambda to a phase-0 rule.
module Main where

{-# NOINLINE combine #-}
combine :: Int -> Int -> Int
combine a b = a * 2 + b

{-# NOINLINE observe #-}
observe :: (Int -> Int -> Int -> Int) -> Int
observe _ = 1

{-# RULES "observe/lambda" [0] forall value.
    observe (\_ _ _ -> value) = 2 #-}

{-# INLINE [0] one #-}
one :: Int -> Int -> Int -> Int -> Int
one _ = \_ _ _ -> combine (combine 3 3) 3

{-# INLINE [0] zero #-}
zero :: Int -> Int -> Int -> Int -> Int
zero = id (\a _ _ _ -> combine (combine a a) a)

class Build a where
    build :: a -> Int -> Int -> Int -> Int

instance Build Bool where
    {-# INLINE [0] build #-}
    build _ = \_ _ _ -> combine (combine 5 5) 5

class Seed a where
    seed :: a -> Int

instance Seed Bool where
    seed _ = 6

instance Seed a => Build [a] where
    {-# INLINE [0] build #-}
    build values = \_ _ _ -> combine (combine (seed (head values)) 6) 6

main :: IO ()
main = print (observe (one 3), observe (zero 4), observe (build True), observe (build [True]))
