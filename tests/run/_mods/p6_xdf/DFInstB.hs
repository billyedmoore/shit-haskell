{-# LANGUAGE TypeFamilies #-}
module DFInstB (DF(..)) where
import DFBase
data instance DF Bool = DFBool Bool deriving Show
