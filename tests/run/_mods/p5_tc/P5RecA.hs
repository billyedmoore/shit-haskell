{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors #-}
module P5RecA (Person(..)) where

data Person = Person { name :: String, score :: Int } deriving Show
