{-# LANGUAGE MagicHash, NoUnliftedNewtypes #-}
module Main where
import GHC.Exts
newtype N = N Int#
main :: IO ()
main = pure ()
