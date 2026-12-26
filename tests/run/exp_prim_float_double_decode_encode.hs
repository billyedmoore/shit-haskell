module Main where
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)

main :: IO ()
main = do
  let f = -3.75 :: Float
      d = 42.125 :: Double
  print (decodeFloat f, encodeFloat (fst (decodeFloat f)) (snd (decodeFloat f)))
  print (decodeFloat d, encodeFloat (fst (decodeFloat d)) (snd (decodeFloat d)))
  print (scaleFloat 3 f, scaleFloat (-2) d)
  let fw = castFloatToWord32 f
      dw = castDoubleToWord64 d
  print (fw, castWord32ToFloat fw)
  print (dw, castWord64ToDouble dw)
  -- Subnormal Float & Double roundtrip
  let subF = castWord32ToFloat 1
      subD = castWord64ToDouble 1
  print (isDenormalized subF, isDenormalized subD)
  print (castFloatToWord32 subF, castDoubleToWord64 subD)
