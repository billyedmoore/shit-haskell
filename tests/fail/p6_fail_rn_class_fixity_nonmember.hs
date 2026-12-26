module Main where
(+-+) :: Int -> Int -> Int
x +-+ y = x + y
class C a where
  infixl 6 +-+
  mc :: a -> Int
main :: IO ()
main = pure ()
