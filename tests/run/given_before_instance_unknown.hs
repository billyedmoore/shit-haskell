{-# LANGUAGE NoPolyKinds #-}
-- A wanted with an unknown type that a given could match is not solved by a top-level
-- instance (random-fu's `resolutionOf2 x` with `HasResolution r` given, against
-- Data.Fixed's `KnownNat n => HasResolution n`).
import Data.Fixed

resolutionOf2 :: HasResolution r => f (g r) -> Integer
resolutionOf2 x = resolution (res x)
  where
    res :: HasResolution r => f (g r) -> g r
    res = undefined

fixedStd :: HasResolution r => [Fixed r]
fixedStd = x
  where
    res = resolutionOf2 x
    x = [MkFixed (res `div` 4)]

main :: IO ()
main = do
  print (fixedStd :: [Centi])
  print (fixedStd :: [Milli])
