{-# LANGUAGE MagicHash #-}
-- Addr# literals bound locally and used in a loop (the Unicode tables' shape), at top level, in
-- a constructor field and through unpackCString#: their bytes, NUL terminator and offsets.
import GHC.Exts

lookupTable :: Int -> Int
lookupTable n = if n < 8 then get table0 n else get table1 (n - 8)
  where
    table0 = "\1\2\3\4\5\6\7\8"#
    table1 = "\200\201\202\203"#
    get a (I# i) = I# (word2Int# (word8ToWord# (indexWord8OffAddr# a i)))
{-# NOINLINE lookupTable #-}

data A = A Addr#

top :: A
top = A "hello\0world"#

greeting :: A
greeting = A "static text"#

main :: IO ()
main = do
  print (sum [lookupTable (i `mod` 12) | i <- [0 .. 200000 :: Int]])
  print (map lookupTable [0 .. 11])
  let A a = top
  print (unpackCString# a, unpackCString# (plusAddr# a 6#))
  let A g = greeting
  print (I# (minusAddr# (plusAddr# g 7#) g), unpackCString# (plusAddr# g 7#))
  print [C# (indexCharOffAddr# g i) | I# i <- [0 .. 11]]
