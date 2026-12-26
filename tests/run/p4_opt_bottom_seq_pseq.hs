module Main where

import Control.Exception (ErrorCall(..), catch, evaluate)
import GHC.Conc (pseq)

catchErr :: a -> IO String
catchErr x =
  (evaluate x >> pure "ok")
    `catch` \(ErrorCall msg) -> pure ("err:" ++ msg)

{-# NOINLINE boom1 #-}
boom1 :: Int
boom1 = error "boom1"

{-# NOINLINE boom2 #-}
boom2 :: Int
boom2 = error "boom2"

{-# NOINLINE keepSecond #-}
keepSecond :: a -> b -> b
keepSecond _ y = y

main :: IO ()
main = do
  r1 <- catchErr (boom1 `seq` (42 :: Int))
  r2 <- catchErr (boom1 `pseq` boom2)
  r3 <- catchErr (keepSecond boom1 (99 :: Int))
  r4 <- catchErr (let x = boom1 in (x `seq` 1) `pseq` (2 :: Int))
  r5 <- catchErr ((\_ -> (7 :: Int)) boom1)
  print [r1, r2, r3, r4, r5]
