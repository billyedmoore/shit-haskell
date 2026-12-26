module RightMod (Item(I1), inspectItem) where

import Base

inspectItem :: Item -> Int
inspectItem (I1 n) = n * 2
inspectItem (I2 s) = length s
