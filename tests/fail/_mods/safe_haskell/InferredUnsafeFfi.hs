{-# LANGUAGE Haskell2010 #-}
module InferredUnsafeFfi (c_sin) where

foreign import ccall "sin" c_sin :: Double -> Double
