{-# LANGUAGE DisambiguateRecordFields, DuplicateRecordFields, OverloadedRecordDot #-}
module Main where
import RecOne
import RecTwo

main :: IO ()
main = do
  let a = R1 { tag = "ok", count = 5 }
      b = R2 { tag = 7, count = True }
  print (a.tag, a.count, b.tag, b.count)
