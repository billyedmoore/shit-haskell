{-# LANGUAGE PatternSynonyms, ExistentialQuantification, ScopedTypeVariables #-}
module Main where
data Box = forall a. Show a => Box a
pattern P :: () => forall a. Show a => a -> a
pattern P x = Box x
main :: IO ()
main = pure ()
