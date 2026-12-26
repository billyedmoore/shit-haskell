module Main where
newtype Wrap = Wrap Int
f :: Wrap -> Int
f (Wrap x) = x
f (Wrap 0) = 1
main :: IO ()
main = print (f (Wrap 2))
