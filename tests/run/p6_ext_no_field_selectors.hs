{-# LANGUAGE NoFieldSelectors, OverloadedRecordDot #-}
module Main where

data User = User { name :: String, age :: Int } deriving Show

-- Because NoFieldSelectors is active, `name` is free as a top-level function!
name :: Int -> String
name n = "fn-" ++ show n

main :: IO ()
main = do
  let u = User "alice" 30
  print (u.name, u.age, name 7)
