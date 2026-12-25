{-# LANGUAGE CApiFFI, ForeignFunctionInterface, InterruptibleFFI, QuasiQuotes, TemplateHaskell #-}
-- Regression test for:
-- 1. TH `ForeignD` (`ImportF` with `CCall`/`CApi`, `Safe`/`Unsafe`/`Interruptible`, and `ExportF`)
-- 2. Quasi-quotations and nested splices inside top-level TH declaration splices
--    (e.g. pantry's `share [...] [persistLowerCase|...|]`) and top-level `quoteDec`.
module Main where

import Foreign.C.Types (CInt(..))
import Language.Haskell.TH (Dec, Q, litE, mkName, normalB, stringL, valD, varP)
import THHelpers

hsAdd :: CInt -> CInt -> CInt
hsAdd a b = a + b

$(genForeignDecls)
$(genForeignExport 'hsAdd)

-- Bare top-level TH declaration splice taking a quasi-quotation (pantry/persistent pattern).
defineEntries [\n -> valD (varP (mkName ("entry_" ++ n))) (normalB (litE (stringL ("ok:" ++ n)))) []] [schemaQQ|
  Blob
  Item
|]

-- Explicit `$(...)` top-level declaration splice with both a quasi-quotation and a nested splice.
$(defineTag [tagQQ|pantry|] $([| 42 :: Int |]))

-- Standalone top-level declaration quasi-quotation (`quoteDec`).
[declQQ| declQQVal |]

main :: IO ()
main = do
  print (c_abs_unsafe (-7))
  c_abs_safe (-11) >>= print
  c_abs_interruptible (-13) >>= print
  print c_char_bit
  print (c_abs_capi (-19))
  print (hsAdd 20 22)
  print schemaEntryCount
  putStrLn entry_Blob
  putStrLn entry_Item
  putStrLn splicedTag
  print declQQVal
