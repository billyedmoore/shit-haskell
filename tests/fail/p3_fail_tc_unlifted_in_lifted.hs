{-# LANGUAGE MagicHash, UnliftedDatatypes #-}
module Main where

import GHC.Exts

data UBox :: UnliftedType where
  UBox :: Int# -> UBox

-- Illegal: unlifted type cannot be placed inside lifted Maybe (kind Type).
bad :: Maybe UBox
bad = Nothing

main :: IO ()
main = pure ()
