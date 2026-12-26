{-# LANGUAGE DataKinds, KindSignatures #-}
module Main (main) where

import Data.Proxy (Proxy(..))

data Switch = On | Off

use :: Proxy On -> Int
use _ = 1

main :: IO ()
main = print (use (Proxy :: Proxy 'On))
