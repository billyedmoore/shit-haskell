-- Local overloaded functions at evidence built by withDict (two different dictionaries from
-- outside: left generic) and with a method that must stay unforced.
{-# LANGUAGE AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
import GHC.Exts (withDict)

class C a where
  value :: Int

run :: Int -> Int
run n = withDict @(C Bool) 10 (go @Bool n) + withDict @(C Bool) 40 (go @Bool n)
  where
    go :: forall a. C a => Int -> Int
    go 0 = value @a
    go k = value @a + go @a (k - 1)

lazy :: forall a. C a => Int -> Int
lazy n = go @a n
  where
    go :: forall b. C b => Int -> Int
    go k | k < 0 = value @b
         | k == 0 = 42
         | otherwise = go @b (k - 1)

main :: IO ()
main = do
  print (run 2)
  print (withDict @(C Bool) (error "unused method" :: Int) (lazy @Bool 2))
