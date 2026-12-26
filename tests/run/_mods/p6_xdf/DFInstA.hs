{-# LANGUAGE TypeFamilies #-}
module DFInstA (DF(..)) where
import DFBase
data instance DF Int = DFInt Int String deriving Show
