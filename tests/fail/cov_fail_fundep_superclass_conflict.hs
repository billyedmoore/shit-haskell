{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies #-}
module Main where
class Det a b | a -> b where
  det :: a -> b
instance Det Int Bool where
  det n = n > 0
bad :: Int -> String
bad = det
main :: IO ()
main = putStrLn (bad 1)
