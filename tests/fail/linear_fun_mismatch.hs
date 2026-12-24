{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE DataKinds #-}
module Main where

import GHC.Exts (FUN, Multiplicity(..))

idFun :: FUN 'One a a
idFun x = x

badCoerce :: a -> a
badCoerce = idFun

main :: IO ()
main = print (badCoerce (1 :: Int))
