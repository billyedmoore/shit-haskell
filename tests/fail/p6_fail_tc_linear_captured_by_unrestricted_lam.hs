{-# LANGUAGE LinearTypes #-}
module Main where
useTwice :: (Int -> a) -> (a, a)
useTwice g = (g 1, g 2)
bad :: a %1 -> (a, a)
bad x = useTwice (\_ -> x)
main :: IO ()
main = pure ()
