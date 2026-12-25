{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
-- Regression test for polykinded class instances distinguished by applied data
-- kinds (kind-apply's `SForLoT` on `l :: LoT Type` vs `l :: LoT (k -> k')`) and
-- overlapping polykinded instance specificity (`LoT k` vs `LoT Type`).
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))

infixr 5 :&&:
data LoT k where
  LoT0   ::                LoT Type
  (:&&:) :: k -> LoT ks -> LoT (k -> ks)

type LoT1 a = a ':&&: 'LoT0
type LoT2 a b = a ':&&: b ':&&: 'LoT0

data SLoT :: forall k. LoT k -> Type where
  SLoT0 :: SLoT 'LoT0
  SLoTA :: Proxy t -> SLoT ts -> SLoT (t ':&&: ts)

class SForLoT (l :: LoT k) where
  slot :: SLoT l

instance (l ~ 'LoT0) => SForLoT (l :: LoT Type) where
  slot = SLoT0

instance (l ~ (t ':&&: ts), SForLoT ts) => SForLoT (l :: LoT (k -> k')) where
  slot = SLoTA Proxy slot

lenSLoT :: SLoT l -> Int
lenSLoT SLoT0        = 0
lenSLoT (SLoTA _ ts) = 1 + lenSLoT ts

-- Overlapping polykinded instances: `LoT Type` is strictly more specific than `LoT k`.
class TagLoT (l :: LoT k) where
  tagLoT :: Proxy l -> String

instance {-# OVERLAPPABLE #-} TagLoT (l :: LoT k) where
  tagLoT _ = "poly"

instance {-# OVERLAPPING #-} TagLoT (l :: LoT Type) where
  tagLoT _ = "type"

main :: IO ()
main = do
  print (lenSLoT (slot :: SLoT 'LoT0))
  print (lenSLoT (slot :: SLoT (LoT1 Int)))
  print (lenSLoT (slot :: SLoT (LoT2 Int Bool)))
  print (lenSLoT (slot :: SLoT (Maybe ':&&: Int ':&&: 'LoT0)))
  putStrLn (tagLoT (Proxy :: Proxy 'LoT0))
  putStrLn (tagLoT (Proxy :: Proxy (LoT1 Int)))
  putStrLn (tagLoT (Proxy :: Proxy (LoT2 Int Bool)))
