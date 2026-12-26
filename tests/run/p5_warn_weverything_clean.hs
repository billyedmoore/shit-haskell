{-# LANGUAGE DataKinds, DerivingStrategies, KindSignatures #-}
module Main (main) where

import Prelude (IO, Int, Show, Eq, print, (+), (==))
import Data.Proxy (Proxy(Proxy))

data Color = Red | Blue
  deriving stock (Eq, Show)

colorTag :: Proxy 'Red -> Int
colorTag Proxy = 7

main :: IO ()
main = print (colorTag Proxy + if Red == Blue then 0 else 1)
