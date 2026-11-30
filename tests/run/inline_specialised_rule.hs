-- A specialised INLINE [0] function must still expose the constructor to the late rule.
module Main where
class C a where one :: a -> Int
instance C Bool where one _ = 7
data D = D Int Int Int Int
{-# NOINLINE h #-}
h :: Int -> Int
h x = x + 1
{-# NOINLINE g #-}
g :: D -> Int
g _ = 1
{-# RULES "g/D" [0] forall a b c d. g (D a b c d) = 2 #-}
{-# INLINE [0] f #-}
f :: C a => a -> Int -> D
f x y = D (h (one x + y)) (h (one x - y)) (h (one x * y)) (h (one x + h y))
main :: IO ()
main = print (g (f True 10))
