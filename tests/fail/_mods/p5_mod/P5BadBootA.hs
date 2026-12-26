module P5BadBootA (useVal) where

import {-# SOURCE #-} P5BadBootB (val)

useVal :: Int -> Int
useVal = val
