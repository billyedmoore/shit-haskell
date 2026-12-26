{-# LANGUAGE RankNTypes #-}
module Main where

newtype CNat = CNat { runCNat :: forall a. (a -> a) -> a -> a }

zero :: CNat
zero = CNat (\_ z -> z)

succC :: CNat -> CNat
succC (CNat n) = CNat (\f z -> f (n f z))

addC :: CNat -> CNat -> CNat
addC (CNat m) (CNat n) = CNat (\f z -> m f (n f z))

mulC :: CNat -> CNat -> CNat
mulC (CNat m) (CNat n) = CNat (\f -> m (n f))

toInt :: CNat -> Int
toInt (CNat n) = n (+ 1) 0

data PolyRec = PolyRec
  { applyBoth :: forall a. (a -> a) -> (a, a) -> (a, a)
  , pickFirst :: forall a b. a -> b -> a
  }

recVal :: PolyRec
recVal = PolyRec
  { applyBoth = \f (x, y) -> (f x, f y)
  , pickFirst = const
  }

main :: IO ()
main = do
  let two = succC (succC zero)
      three = succC two
      five = addC two three
      six = mulC two three
  print (toInt five, toInt six)
  print (applyBoth recVal (+ (1 :: Int)) (10, 20))
  print (applyBoth recVal not (True, False))
  print (pickFirst recVal "ok" (99 :: Int))
