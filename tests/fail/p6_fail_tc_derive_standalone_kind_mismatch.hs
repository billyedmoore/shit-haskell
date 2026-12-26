{-# LANGUAGE StandaloneDeriving #-}
module Main where
data Box a = Box a
deriving instance Eq Box
main :: IO ()
main = pure ()
