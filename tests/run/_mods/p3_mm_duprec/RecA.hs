{-# LANGUAGE NoFieldSelectors #-}
module RecA (User(..)) where
data User = User { name :: String, age :: Int } deriving (Show)
