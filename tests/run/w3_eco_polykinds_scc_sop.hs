{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
module Main where

import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy(..))

-- Minimized sop-core repro:
-- 1. All must be generalised in an earlier SCC before All2 uses it at two kinds.
-- 2. SList :: [k] -> Type must preserve exact arrow count from dd.kind_sig.
type family AllF (c :: k -> Constraint) (xs :: [k]) :: Constraint where
  AllF c '[]       = ()
  AllF c (x ': xs) = (c x, All c xs)

class AllF c xs => All (c :: k -> Constraint) (xs :: [k])
instance All c '[]
instance (c x, All c xs) => All c (x ': xs)

type All2 c = All (All c)

data SList :: [k] -> Type where
  SNil  :: SList '[]
  SCons :: SList xs -> SList (x ': xs)

lenSList :: SList xs -> Int
lenSList SNil       = 0
lenSList (SCons xs) = 1 + lenSList xs

checkAll2 :: All2 Show xss => Proxy xss -> Int
checkAll2 _ = 1

main :: IO ()
main = do
  print (checkAll2 (Proxy :: Proxy '[ '[Int, Bool], '[Char] ]))
  print (lenSList (SCons (SCons SNil) :: SList '[Int, Bool]))
