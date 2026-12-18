-- Integer operations on values of one or two 64-bit limbs (beyond Int's range): shifts,
-- testBit, conversion to Double (round-to-nearest-even), encodeFloat, quotRem and divMod.
import Data.Bits

vals :: [Integer]
vals =
  concat
    [ [v, negate v]
    | v <-
        [ 2 ^ (63 :: Int)
        , 2 ^ (63 :: Int) + 1
        , 2 ^ (64 :: Int) - 1
        , 2 ^ (64 :: Int)
        , 2 ^ (64 :: Int) + 1
        , 2 ^ (63 :: Int) + 2 ^ (10 :: Int)
        , 2 ^ (63 :: Int) + 3 * 2 ^ (10 :: Int)
        , 2 ^ (117 :: Int) + 2 ^ (64 :: Int)
        , 2 ^ (127 :: Int) + 12345
        , 2 ^ (128 :: Int) - 1
        , 0x0fedcba9876543211234567890abcdef
        ]
    ]

-- Not 2^63: `encodeFloat (minBound :: Int) e` hits a GHC quirk (intEncodeDouble negates minBound
-- with overflow and returns the wrong sign).
exact :: [Integer]
exact = concat [[v, negate v] | v <- [2 ^ (64 :: Int), 2 ^ (63 :: Int) + 2 ^ (11 :: Int), 2 ^ (100 :: Int) + 2 ^ (60 :: Int), 2 ^ (127 :: Int)]]

main :: IO ()
main = do
  print [v `shiftR` k | v <- vals, k <- [0, 1, 7, 63, 64, 65, 127, 200]]
  print [v `shiftL` k | v <- vals, k <- [0, 1, 3, 60]]
  print [toInteger (minBound :: Int) `shiftL` k | k <- [1, 64, 65]]
  print [testBit v k | v <- vals, k <- [0, 1, 10, 11, 63, 64, 65, 117, 127, 128, 300]]
  print [fromInteger v :: Double | v <- vals]
  print [encodeFloat v e :: Double | v <- exact, e <- [-70, -1, 0, 3]]
  print [(v `quotRem` w, v `divMod` w) | v <- vals, w <- vals]
  print [v `quotRem` 7 | v <- vals]
