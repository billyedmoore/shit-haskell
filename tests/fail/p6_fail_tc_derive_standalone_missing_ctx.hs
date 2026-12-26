{-# LANGUAGE StandaloneDeriving #-}
module Main where
data Wrap a = Wrap a
deriving instance Eq (Wrap a)
main :: IO ()
main = pure ()
