module BootA where

import BootB

data TreeA = NodeA Int ForestB

sumTreeA :: TreeA -> Int
sumTreeA (NodeA n f) = n + sumForestB f
