{-# LANGUAGE PatternSynonyms #-}
module Main where

data NumTag = NegTag | PosTag

pattern PNeg :: NumTag
pattern PNeg = NegTag

{-# COMPLETE PNeg, NoSuchPat :: NumTag #-}

main :: IO ()
main = pure ()
