module RuleLib (twice, triple) where

{-# NOINLINE [1] twice #-}
twice :: Int -> Int
twice x = x + x

{-# NOINLINE [1] triple #-}
triple :: Int -> Int
triple x = x + x + x

{-# RULES "triple/twice" forall x. triple (twice x) = x * 6 #-}

{-# SPECIALIZE quad :: Int -> Int #-}
quad :: Num a => a -> a
quad x = x + x + x + x
