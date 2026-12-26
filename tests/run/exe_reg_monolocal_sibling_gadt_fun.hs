{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
-- Regression test for dataframe-lazy `DataFrame.Lazy.IO.Binary`:
-- Under GADTs (MonoLocalBinds), a non-closed local function with a GADT case
-- (`showText`) referenced by a sibling binding (`texts`) in the same `let`
-- must stay deferred so the sibling use fixes its monomorphic type `a -> String`
-- before checking the GADT branch.
module Main where

import Data.Type.Equality (TestEquality (testEquality), (:~:) (Refl))
import Type.Reflection (Typeable, typeRep)

data Col where
  BoxedCol :: (Show a, Typeable a) => [a] -> Col

renderCol :: Col -> [String]
renderCol (BoxedCol (xs :: [a])) =
  let showText x = case testEquality (typeRep @a) (typeRep @String) of
        Just Refl -> x
        Nothing -> show x
      texts = map showText xs
   in texts

main :: IO ()
main = do
  print (renderCol (BoxedCol ["hi", "there"]))
  print (renderCol (BoxedCol [1 :: Int, 2, 3]))
