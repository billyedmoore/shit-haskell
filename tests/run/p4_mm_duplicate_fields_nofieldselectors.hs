{-# LANGUAGE OverloadedRecordDot, DuplicateRecordFields, DisambiguateRecordFields, RecordWildCards #-}
module Main where

import RecA
import RecB

describeBeta :: Beta -> (String, Int)
describeBeta Beta{..} = (label, val)

main :: IO ()
main = do
  let a = Alpha { label = "a", val = 10 }
      b = Beta { label = "b", val = 20 }
  -- OverloadedRecordDot works on Alpha (even with NoFieldSelectors) and Beta without ambiguity
  print (a.label, a.val, b.label, b.val, describeBeta b)
