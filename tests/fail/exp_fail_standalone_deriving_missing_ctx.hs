{-# LANGUAGE StandaloneDeriving #-}
module Main where
data Box a = Box a
deriving instance Show (Box a)
main :: IO ()
main = pure ()
