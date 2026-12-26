{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH
import P4THHelpers

main :: IO ()
main = do
  let roles :: [String]
      roles = $(do
        rs <- reifyRoles ''RoleDemo
        let ss = map show rs
        [| ss |])
      instCount :: Int
      instCount = $(do
        is <- reifyInstances ''ReifyCls [ConT ''Int]
        let n = length is
        [| n |])
      noInstCount :: Int
      noInstCount = $(do
        is <- reifyInstances ''ReifyCls [ConT ''Bool]
        let n = length is
        [| n |])
  print (roles, instCount, noInstCount)
