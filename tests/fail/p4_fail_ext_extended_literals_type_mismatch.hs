{-# LANGUAGE ExtendedLiterals, MagicHash #-}
module Main where
import GHC.Exts
x :: Int#
x = 42#Word8
main :: IO ()
main = pure ()
