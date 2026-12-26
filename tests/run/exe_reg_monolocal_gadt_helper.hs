{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- Regression test for dataframe-core `Combine.hs`:
-- Under MonoLocalBinds, a non-branching local function inside a GADT branch
-- must not be deferred past the GADT branch boundary so its body sees the
-- local GADT givens instead of leaking unsolved constraints.
module Main where

class Tag a where
  tagVal :: a -> Int

instance Tag Int where
  tagVal x = x * 2

data STag a where
  STagYes :: Tag a => STag a
  STagNo  :: STag a

useWith :: Tag a => (Int -> a) -> Int
useWith f = tagVal (f 5)

extract :: forall a. STag a -> a -> (a -> Int) -> Int
extract st x fallback =
  case st of
    STagYes ->
      let pairAt i = x
          g i = tagVal (pairAt i) + i
       in useWith pairAt + g 10
    STagNo ->
      let g i = fallback x + i
       in g 10

main :: IO ()
main = do
  print (extract (STagYes :: STag Int) 21 (const 0))
  print (extract (STagNo :: STag String) "hello" length)
