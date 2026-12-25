{-# LANGUAGE TemplateHaskell #-}
module Main where

import GenHelpers

data Shape
  = Point
  | Circle Double
  | Rect { rectW :: Int, rectH :: Int }
  deriving Show

data User = User
  { userId   :: Int
  , userName :: String
  , userRole :: String
  }
  deriving Show

mkTagFn ''Shape

main :: IO ()
main = do
  print ($(conCount ''Shape) :: Int)
  print ($(conCount ''Bool) :: Int)
  print $(fieldNames ''User)
  print (map tagOf_Shape [Point, Circle 2.5, Rect 3 4])
  print (map $$(typedStep) [0, 1, 5, 10])
