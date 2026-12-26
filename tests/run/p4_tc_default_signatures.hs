{-# LANGUAGE DefaultSignatures #-}
module Main where

class Render a where
  render :: a -> String
  default render :: Show a => a -> String
  render = ("show:" ++) . show

data Plain = Plain Int deriving Show
instance Render Plain

data Custom = Custom Int
instance Render Custom where
  render (Custom n) = "custom:" ++ show (n * 2)

main :: IO ()
main = do
  putStrLn (render (Plain 5))
  putStrLn (render (Custom 5))
