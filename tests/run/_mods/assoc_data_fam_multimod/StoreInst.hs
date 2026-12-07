{-# LANGUAGE TypeFamilies #-}

module StoreInst
  ( Store(..)
  , Box(..)
  ) where

import StoreClass

instance Store Int where
  data Box Int = IntBox { unIntBox :: Int, boxTag :: String }
    deriving (Eq, Show)
  putBox n = IntBox n "int"
  getBox (IntBox n _) = n

instance Store Bool where
  newtype Box Bool = BoolBox Bool
    deriving (Eq, Show)
  putBox = BoolBox
  getBox (BoolBox b) = b
