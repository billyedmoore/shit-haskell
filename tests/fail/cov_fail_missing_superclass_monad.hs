module Main where
newtype M a = M a deriving Functor
instance Monad M where
  M x >>= k = k x
main :: IO ()
main = pure ()
