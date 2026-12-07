{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Main where

data D = D Int deriving newtype Eq

main :: IO ()
main = pure ()
