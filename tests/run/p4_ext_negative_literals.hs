{-# LANGUAGE NegativeLiterals #-}
module Main where

newtype Track = Track String deriving Show

instance Num Track where
  fromInteger n = Track ("fromInteger:" ++ show n)
  negate (Track s) = Track ("negate(" ++ s ++ ")")
  (+) = undefined; (*) = undefined; abs = undefined; signum = undefined

main :: IO ()
main = print (-5 :: Track)
