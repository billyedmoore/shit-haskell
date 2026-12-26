{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH
import P4THHelpers

main :: IO ()
main = do
  let summary :: [String]
      summary = $(do
        let tag info = case info of
              TyConI (DataD {})       -> "data"
              TyConI (NewtypeD {})    -> "newtype"
              TyConI (TySynD {})      -> "tysyn"
              ClassI {}               -> "class"
              FamilyI (OpenTypeFamilyD {}) _ -> "open-tf"
              FamilyI (ClosedTypeFamilyD {}) _ -> "closed-tf"
              FamilyI (DataFamilyD {}) _ -> "datafam"
              VarI {}                 -> "var"
              DataConI {}             -> "datacon"
              _                       -> "other"
        infos <- mapM reify
          [ ''ReifyADT, ''ReifyNew, ''ReifySyn, ''ReifyCls
          , ''OpenTF, ''ClosedTF, ''DataFam, 'reifyVal, 'RC1
          ]
        let tags = map tag infos
        [| tags |])
  print summary
