{-# LANGUAGE OverloadedRecordDot, DataKinds, MultiParamTypeClasses, FlexibleInstances #-}
module Main where
import GHC.Records

data Inner = Inner { val :: Int }
data Outer = Outer { inner :: Inner, factor :: Int }

instance HasField "scaled" Outer Int where
  getField o = o.inner.val * o.factor

main :: IO ()
main = do
  let o = Outer (Inner 7) 6
  print (o.inner.val, o.factor, o.scaled)
