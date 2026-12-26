{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH.Syntax (Lift(..))
import LiftHelper (Config(..), makeAdder)

liftedCfg :: Config (Maybe Int)
liftedCfg = $(lift (Detailed "app" (Just 7) [True, False]))

liftedSimple :: Config Int
liftedSimple = $$(liftTyped (Simple 42))

hygienicTest :: Int -> Int
hygienicTest x = let f = $(makeAdder 10) in f x + x

main :: IO ()
main = do
  print liftedCfg
  print liftedSimple
  print (hygienicTest 5)
