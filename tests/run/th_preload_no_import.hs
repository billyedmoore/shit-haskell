{-# LANGUAGE TemplateHaskell, KindSignatures, RoleAnnotations, OverloadedRecordDot #-}
module Main where

-- Verify Template Haskell quotes/splices work without importing Language.Haskell.TH
-- (GHC.Internal.TH.Lib / Syntax / Lift are preloaded automatically).

$([d|
  type role PhantomBox phantom
  data PhantomBox (a :: *) = PhantomBox Int
  |])

data Rec = Rec { val :: Int }

bigLit :: Integer
bigLit = $([| 1000000000000000000000000000000 + (-1000000000000000000000000000000 + 42 :: Integer) |])

getRec :: Rec -> (Int, Int)
getRec = $([| \r -> (r.val, (.val) r) |])

main :: IO ()
main = do
  print bigLit
  case (PhantomBox 7 :: PhantomBox Bool) of
    PhantomBox n -> print n
  print (getRec (Rec 99))
