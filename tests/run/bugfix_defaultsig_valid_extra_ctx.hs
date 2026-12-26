{-# LANGUAGE DefaultSignatures #-}
module Main where

class Render a where
  render :: a -> String
  default render :: Show a => a -> String
  render x = "show:" ++ show x

data Tag = TagA | TagB deriving Show
instance Render Tag

data Custom = Custom Int
instance Render Custom where
  render (Custom n) = "custom:" ++ show n

main :: IO ()
main = do
  putStrLn (render TagA)
  putStrLn (render (Custom 7))
