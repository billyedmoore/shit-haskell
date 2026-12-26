{-# LANGUAGE Haskell2010, PolymorphicComponents #-}
module Main where

data Mapper = Mapper { runMap :: forall a. [a] -> [a] }

main :: IO ()
main = do
  let m = Mapper reverse
  print (runMap m [1, 2, 3 :: Int], runMap m "abc")
