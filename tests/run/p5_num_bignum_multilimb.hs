module Main (main) where

import Data.Bits
import Numeric.Natural (Natural)

main :: IO ()
main = do
  let a :: Integer
      a = (1 `shiftL` 300) + (1 `shiftL` 193) - 12345678901234567890123456789
      b :: Integer
      b = (1 `shiftL` 170) - (1 `shiftL` 65) + 98765432109876543210987654321
      negA = negate a
  print (a + b)
  print (a - b)
  print (a * b)
  print (negA * b)
  print (a `quotRem` b)
  print (negA `quotRem` b)
  print (a `divMod` (-b))
  print (negA `divMod` b)
  print (negA `divMod` (-b))
  print (gcd a b, lcm (a `rem` (10^40)) (b `rem` (10^40)))

  -- Bitwise ops on multi-limb signed Integers (two's complement)
  print (a .&. b)
  print (a .|. b)
  print (a `xor` b)
  print (negA .&. b)
  print (negA .|. (-b))
  print (complement negA == a - 1)
  print (a `shiftR` 190, negA `shiftR` 190)
  print (map (testBit a) [0, 1, 64, 193, 299, 300, 301])
  print (popCount (fromIntegral ((1 `shiftL` 200) - 1 :: Integer) :: Natural))

  -- Natural multi-limb arithmetic
  let na, nb :: Natural
      na = fromInteger a
      nb = fromInteger b
  print (na + nb)
  print (na - nb)
  print (na * nb)
  print (na `quotRem` nb)
  print (na .&. nb, na .|. nb, na `xor` nb)
  print (na `shiftL` 73 `shiftR` 73 == na)

  -- Big decimal show/read roundtrip & power
  let big = (3 :: Integer) ^ (250 :: Int)
  print (read (show big) == big)
  print (read (show (negate big)) == negate big)
  print (length (show big))
