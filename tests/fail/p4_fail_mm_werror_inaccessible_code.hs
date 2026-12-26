{-# LANGUAGE GADTs, TypeApplications #-}
module Main where

import Data.Typeable (eqT, (:~:)(..))

bad :: Bool
bad = case eqT @Int @Bool of
  Just Refl -> True
  Nothing   -> False

main :: IO ()
main = print bad
