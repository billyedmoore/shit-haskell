{-# LANGUAGE GADTs, RoleAnnotations #-}
module Main where

-- Illegal: GADT equality forces `a` to be nominal, so representational role annotation is invalid.
type role EqBox representational
data EqBox a where
  MkEqBox :: EqBox Int

main :: IO ()
main = pure ()
