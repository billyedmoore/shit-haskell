{-# LANGUAGE Haskell2010 #-}
module Main where
class C a where f :: a -> Int
instance C (Maybe Int) where f _ = 1
main :: IO ()
main = print (f (Just (1 :: Int)))
