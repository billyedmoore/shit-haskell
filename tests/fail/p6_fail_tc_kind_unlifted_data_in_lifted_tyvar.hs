{-# LANGUAGE UnliftedDatatypes, StandaloneKindSignatures #-}
module Main where
import GHC.Exts
type U :: UnliftedType
data U = U Int
bad :: U -> U
bad x = id x
main :: IO ()
main = pure ()
