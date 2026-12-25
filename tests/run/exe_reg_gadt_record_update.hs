{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
-- Regression for ghc-lib-parser's `GHC.Unit.Module.ModIface.clear_mi_hi_bytes`:
-- a record update whose updated field RHS is a GADT `case` whose branches refine
-- the record's phase type parameter requires bidirectional expected-type
-- propagation into `RecUpd` (and deferred checking of GADT `case` arguments).
module Main where

import Data.Proxy (Proxy (..))

data StrictMaybe a = SNothing | SJust !a deriving (Show)

data ModIfacePhase = ModIfaceCore | ModIfaceFinal

data IfaceBinHandle (phase :: ModIfacePhase) where
  PartialIfaceBinHandle :: IfaceBinHandle 'ModIfaceCore
  FullIfaceBinHandle    :: !(StrictMaybe Int) -> IfaceBinHandle 'ModIfaceFinal

showBinHandle :: IfaceBinHandle phase -> String
showBinHandle PartialIfaceBinHandle   = "Partial"
showBinHandle (FullIfaceBinHandle mb) = "Full " ++ show mb

type family IfaceFinalExts (phase :: ModIfacePhase)
type instance IfaceFinalExts 'ModIfaceCore  = ()
type instance IfaceFinalExts 'ModIfaceFinal = Int

data ModIface_ (phase :: ModIfacePhase) = PrivateModIface
  { mi_name_       :: String
  , mi_hi_bytes_   :: !(IfaceBinHandle phase)
  , mi_final_exts_ :: !(IfaceFinalExts phase)
  }

pattern ModIface :: String -> IfaceBinHandle phase -> IfaceFinalExts phase -> ModIface_ phase
pattern ModIface { mi_name, mi_hi_bytes, mi_final_exts } <- PrivateModIface
  { mi_name_ = mi_name
  , mi_hi_bytes_ = mi_hi_bytes
  , mi_final_exts_ = mi_final_exts
  }

-- Exact pattern from GHC.Unit.Module.ModIface.clear_mi_hi_bytes:
clear_mi_hi_bytes :: ModIface_ phase -> ModIface_ phase
clear_mi_hi_bytes iface = iface
  { mi_hi_bytes_ = case mi_hi_bytes iface of
      PartialIfaceBinHandle -> PartialIfaceBinHandle
      FullIfaceBinHandle _  -> FullIfaceBinHandle SNothing
  }

-- Record update inside an `if` branch with expected type:
clearIf :: Bool -> ModIface_ phase -> ModIface_ phase
clearIf b iface =
  if b
    then iface
      { mi_hi_bytes_ = case mi_hi_bytes iface of
          PartialIfaceBinHandle -> PartialIfaceBinHandle
          FullIfaceBinHandle _  -> FullIfaceBinHandle SNothing
      }
    else iface

-- Record with NO other phase-mentioning field:
data HandleBox (phase :: ModIfacePhase) = HandleBox
  { hbTag    :: String
  , hbHandle :: !(IfaceBinHandle phase)
  }

clearBox :: HandleBox phase -> HandleBox phase
clearBox box = box
  { hbHandle = case hbHandle box of
      PartialIfaceBinHandle -> PartialIfaceBinHandle
      FullIfaceBinHandle _  -> FullIfaceBinHandle SNothing
  }

-- Polymorphic GADT record update changing the phase index via a type family:
type family Opposite (phase :: ModIfacePhase) :: ModIfacePhase where
  Opposite 'ModIfaceCore  = 'ModIfaceFinal
  Opposite 'ModIfaceFinal = 'ModIfaceCore

flipBox :: HandleBox phase -> HandleBox (Opposite phase)
flipBox box = box
  { hbHandle = case hbHandle box of
      PartialIfaceBinHandle -> FullIfaceBinHandle (SJust 99)
      FullIfaceBinHandle _  -> PartialIfaceBinHandle
  }

-- Record update WITHOUT a type signature where an unchanged `Proxy phase` field
-- appears AFTER the updated GADT `case` field:
data Tracked (phase :: ModIfacePhase) = Tracked
  { trHandle :: !(IfaceBinHandle phase)
  , trProxy  :: Proxy phase
  }

clearTrackedNoSig r = r
  { trHandle = case trHandle r of
      PartialIfaceBinHandle -> PartialIfaceBinHandle
      FullIfaceBinHandle _  -> FullIfaceBinHandle SNothing
  }

-- Record construction WITHOUT a type signature where a GADT `case` field
-- appears BEFORE a `Proxy phase` field:
rebuildTrackedNoSig r = Tracked
  { trHandle = case trHandle r of
      PartialIfaceBinHandle -> PartialIfaceBinHandle
      FullIfaceBinHandle _  -> FullIfaceBinHandle SNothing
  , trProxy = trProxy r
  }

-- Ordinary polymorphic record update (changing a type parameter):
data Pair a b = Pair { pfst :: a, psnd :: b } deriving (Show)

changeFst :: Pair Int String -> Pair Bool String
changeFst p = p { pfst = True }

changeFstNoSig p = p { pfst = True }

main :: IO ()
main = do
  let coreIface  = PrivateModIface "Core" PartialIfaceBinHandle ()
      finalIface = PrivateModIface "Final" (FullIfaceBinHandle (SJust 42)) 7
  putStrLn (mi_name (clear_mi_hi_bytes coreIface) ++ ": " ++ showBinHandle (mi_hi_bytes (clear_mi_hi_bytes coreIface)))
  putStrLn (mi_name (clear_mi_hi_bytes finalIface) ++ ": " ++ showBinHandle (mi_hi_bytes (clear_mi_hi_bytes finalIface)))
  putStrLn (showBinHandle (mi_hi_bytes (clearIf True finalIface)))
  putStrLn (showBinHandle (mi_hi_bytes (clearIf False finalIface)))
  let b1 = HandleBox "b1" PartialIfaceBinHandle
      b2 = HandleBox "b2" (FullIfaceBinHandle (SJust 10))
  putStrLn (hbTag (clearBox b1) ++ ": " ++ showBinHandle (hbHandle (clearBox b1)))
  putStrLn (hbTag (clearBox b2) ++ ": " ++ showBinHandle (hbHandle (clearBox b2)))
  putStrLn (showBinHandle (hbHandle (flipBox b1)))
  putStrLn (showBinHandle (hbHandle (flipBox b2)))
  let t1 = Tracked PartialIfaceBinHandle (Proxy :: Proxy 'ModIfaceCore)
      t2 = Tracked (FullIfaceBinHandle (SJust 5)) (Proxy :: Proxy 'ModIfaceFinal)
  putStrLn (showBinHandle (trHandle (clearTrackedNoSig t1)))
  putStrLn (showBinHandle (trHandle (clearTrackedNoSig t2)))
  putStrLn (showBinHandle (trHandle (rebuildTrackedNoSig t1)))
  putStrLn (showBinHandle (trHandle (rebuildTrackedNoSig t2)))
  print (changeFst (Pair 1 "ok"))
  print (changeFstNoSig (Pair (2 :: Int) "no-sig"))
