{-# LANGUAGE MagicHash, UnboxedSums #-}
module Main where

import GHC.Exts

showS :: (# Int# | Double# #) -> String
showS (# i | #) = show (I# i)
showS (# | d #) = show (D# d)

mkS :: Int -> (# Int# | Double# #)
mkS (I# n) = (# n | #)

-- (.) requires lifted intermediate type `b :: Type`, must reject unboxed sum
bad :: Int -> String
bad = showS . mkS

main :: IO ()
main = putStrLn (bad 5)
