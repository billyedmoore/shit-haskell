{-# LANGUAGE TypeApplications, ScopedTypeVariables #-}
module Main where
f :: forall a b. a -> b -> (a, b)
f x y = (x, y)
bad :: (Int, Bool)
bad = f @Bool @Int 1 True
main :: IO ()
main = print bad
