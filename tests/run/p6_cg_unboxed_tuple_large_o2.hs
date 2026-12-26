{-# LANGUAGE UnboxedTuples, MagicHash #-}
module Main where
import GHC.Exts

{-# NOINLINE step8 #-}
step8 :: Int -> (# Int#, Double#, Word#, Int, Int#, Double#, Word#, Int #)
      -> (# Int#, Double#, Word#, Int, Int#, Double#, Word#, Int #)
step8 0 t = t
step8 n (# a, b, c, d, e, f, g, h #) =
  step8 (n - 1)
    (# a +# 1#, b +## 0.5##, c `plusWord#` 2##, d + 3
     , e +# 4#, f +## 1.25##, g `plusWord#` 5##, h + 6 #)

main :: IO ()
main =
  case step8 15 (# 0#, 0.0##, 0##, 0, 10#, 1.0##, 10##, 10 #) of
    (# a, b, c, d, e, f, g, h #) ->
      print (I# a, D# b, W# c, d, I# e, D# f, W# g, h)
