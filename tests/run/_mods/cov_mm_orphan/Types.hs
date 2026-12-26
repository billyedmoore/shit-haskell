{-# LANGUAGE FlexibleInstances #-}
module Types (Wrap(..)) where
import Cls
newtype Wrap a = Wrap a deriving Show
instance {-# OVERLAPPABLE #-} Show a => Describe (Wrap a) where
  describe (Wrap x) = "generic:" ++ show x
