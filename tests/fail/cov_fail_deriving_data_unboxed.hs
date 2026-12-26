{-# LANGUAGE DeriveDataTypeable, MagicHash #-}
module Main where
import Data.Data (Data)
import GHC.Exts (Int#)
data Bad = Bad Int# deriving Data
main :: IO ()
main = pure ()
