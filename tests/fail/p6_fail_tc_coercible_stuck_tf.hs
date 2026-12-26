{-# LANGUAGE TypeFamilies #-}
module Main where
import Data.Coerce
type family F a
bad :: F a -> a
bad = coerce
main :: IO ()
main = pure ()
