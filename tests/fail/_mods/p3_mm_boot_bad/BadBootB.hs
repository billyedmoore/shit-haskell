module BadBootB (bar) where
import {-# SOURCE #-} BadBootA

bar :: Int -> Int
bar n = if n <= 0 then 0 else foo (n - 1)
