module Main where
class C a where
  badMethod :: Show b => a -> Int
main :: IO ()
main = pure ()
