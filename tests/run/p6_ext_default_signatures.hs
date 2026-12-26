{-# LANGUAGE DefaultSignatures, DeriveGeneric, FlexibleContexts #-}
module Main where

class Describe a where
  describe :: a -> String
  default describe :: Show a => a -> String
  describe x = "default:" ++ show x

data UseDef = UseDef Int deriving Show
instance Describe UseDef

data Custom = Custom Int
instance Describe Custom where
  describe (Custom n) = "custom:" ++ show (n * 2)

main :: IO ()
main = do
  putStrLn (describe (UseDef 7))
  putStrLn (describe (Custom 7))
