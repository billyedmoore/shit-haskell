{-# LANGUAGE UnliftedNewtypes, MagicHash, StandaloneKindSignatures #-}
module Main where
import Data.Kind
import GHC.Exts
type N :: Type
newtype N = N Int#
main :: IO ()
main = pure ()
