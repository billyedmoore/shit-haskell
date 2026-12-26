{-# LANGUAGE NoFieldSelectors #-}
module RecB (Pet(..)) where
data Pet = Pet { name :: String, legs :: Int } deriving (Show)
