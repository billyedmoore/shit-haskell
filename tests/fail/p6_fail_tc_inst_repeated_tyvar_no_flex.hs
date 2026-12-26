{-# LANGUAGE Haskell2010 #-}
module Main where
class C a where f :: a -> Int
instance C (Either a a) where f _ = 1
main :: IO ()
main = print (f (Left (1 :: Int) :: Either Int Int))
