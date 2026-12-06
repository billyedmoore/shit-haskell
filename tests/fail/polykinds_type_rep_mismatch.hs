{-# LANGUAGE MagicHash #-}
-- Unboxed Int# has kind TYPE 'IntRep, which cannot instantiate a lifted Type parameter.
module Main where

import GHC.Exts (Int#)

bad :: Maybe Int#
bad = Nothing

main :: IO ()
main = pure ()
