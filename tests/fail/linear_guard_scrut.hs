{-# LANGUAGE LinearTypes #-}
module Main where

badGuard :: Bool %1 -> a %1 -> a
badGuard b x
  | b         = x
  | otherwise = x

main :: IO ()
main = print (badGuard True (1 :: Int))
