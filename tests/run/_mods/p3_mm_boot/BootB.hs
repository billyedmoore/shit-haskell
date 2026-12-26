module BootB (B(..), evalB) where
import {-# SOURCE #-} BootA

data B = BWrap A N

evalB :: B -> Int
evalB (BWrap a (N k)) = evalC a + k
