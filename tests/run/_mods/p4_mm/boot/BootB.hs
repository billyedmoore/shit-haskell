module BootB where

import {-# SOURCE #-} BootA

data ForestB = EmptyF | ConsF TreeA ForestB

sumForestB :: ForestB -> Int
sumForestB EmptyF      = 0
sumForestB (ConsF t f) = sumTreeA t + sumForestB f
