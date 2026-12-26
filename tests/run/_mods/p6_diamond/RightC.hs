module RightC (module BaseD, fromRight) where
import BaseD
fromRight :: Shared -> Int
fromRight (Shared n) = n + 10
