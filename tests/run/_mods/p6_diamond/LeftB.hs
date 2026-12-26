module LeftB (module BaseD, fromLeft) where
import BaseD
fromLeft :: Shared -> Int
fromLeft (Shared n) = n * 2
