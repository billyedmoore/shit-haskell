{-# LANGUAGE TemplateHaskellQuotes #-}
module THHelpers
  ( genForeignDecls
  , genForeignExport
  , schemaQQ
  , tagQQ
  , declQQ
  , defineEntries
  , defineTag
  ) where

import Foreign.C.Types (CInt)
import Language.Haskell.TH
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax (lift)

-- Generates ForeignD ImportF declarations covering CCall (Unsafe/Safe) and CApi (value + function).
genForeignDecls :: Q [Dec]
genForeignDecls = do
  tyCInt <- [t| CInt |]
  tyPure <- [t| CInt -> CInt |]
  tyIO   <- [t| CInt -> IO CInt |]
  pure
    [ ForeignD (ImportF CCall Unsafe "abs" (mkName "c_abs_unsafe") tyPure)
    , ForeignD (ImportF CCall Safe "abs" (mkName "c_abs_safe") tyIO)
    , ForeignD (ImportF CCall Interruptible "abs" (mkName "c_abs_interruptible") tyIO)
    , ForeignD (ImportF CApi Unsafe "limits.h value CHAR_BIT" (mkName "c_char_bit") tyCInt)
    , ForeignD (ImportF CApi Unsafe "stdlib.h abs" (mkName "c_abs_capi") tyPure)
    ]

-- Generates a ForeignD ExportF declaration targeting a top-level Haskell binding.
genForeignExport :: Name -> Q [Dec]
genForeignExport target = do
  ty <- [t| CInt -> CInt -> CInt |]
  pure [ForeignD (ExportF CCall "hs_th_reg_add" target ty)]

-- Expression quasi-quoter mimicking persistent's `[persistLowerCase|...|]` passed to a top-level TH splice.
schemaQQ :: QuasiQuoter
schemaQQ = QuasiQuoter
  { quoteExp  = \s -> lift (filter (not . null) (map (dropWhile (== ' ')) (lines s)))
  , quotePat  = error "schemaQQ: quotePat unused"
  , quoteType = error "schemaQQ: quoteType unused"
  , quoteDec  = error "schemaQQ: quoteDec unused"
  }

tagQQ :: QuasiQuoter
tagQQ = QuasiQuoter
  { quoteExp  = litE . stringL
  , quotePat  = error "tagQQ: quotePat unused"
  , quoteType = error "tagQQ: quoteType unused"
  , quoteDec  = error "tagQQ: quoteDec unused"
  }

-- Standalone top-level declaration quasi-quoter (uses `quoteDec`).
declQQ :: QuasiQuoter
declQQ = QuasiQuoter
  { quoteExp  = error "declQQ: quoteExp unused"
  , quotePat  = error "declQQ: quotePat unused"
  , quoteType = error "declQQ: quoteType unused"
  , quoteDec  = \s ->
      let name = mkName (filter (/= ' ') (concat (lines s)))
      in [d| $(varP name) = (99 :: Int) |]
  }

defineEntries :: [String -> Q Dec] -> [String] -> Q [Dec]
defineEntries gens names = do
  ds <- sequence [g n | n <- names, g <- gens]
  countDec <- valD (varP (mkName "schemaEntryCount")) (normalB (lift (length names))) []
  pure (countDec : ds)

defineTag :: String -> Int -> Q [Dec]
defineTag label n =
  sequence
    [ valD (varP (mkName "splicedTag")) (normalB (lift (label ++ ":" ++ show n))) []
    ]
