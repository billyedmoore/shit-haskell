module LeftMod (module Base, mkLeft) where

import Base

mkLeft :: Int -> Item
mkLeft n = I1 (n + baseVal)
