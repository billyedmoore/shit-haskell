{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
module Main where

-- Non-wildcard type variable `a` must stay rigid even inside a partial signature.
badRigid :: a -> _
badRigid x = not x

main :: IO ()
main = print (badRigid True)
