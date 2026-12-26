{-# LANGUAGE EmptyDataDecls, NoEmptyDataDeriving #-}
module Main where
data V deriving Eq
main :: IO ()
main = pure ()
