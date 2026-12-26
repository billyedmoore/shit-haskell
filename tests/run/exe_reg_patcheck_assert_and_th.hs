{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyCase #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}
{-# OPTIONS_GHC -Wall -Werror #-}

-- Regression test for:
-- 1. parameterized-utils (cryptol): GADT constructors whose existential
--    constraint reduces to TypeError via a constraint family (e.g. `1 <= 0`
--    via `Assert (1 <=? 0) (LeErrMsg 1 0)`) are uninhabited for exhaustiveness.
-- 2. sbv (keiro-dsl): TH-spliced pattern matches are `Generated` and do not
--    trigger `-Wincomplete-patterns` under `-Wall -Werror`.

module Main where

import GHC.TypeNats
import qualified Language.Haskell.TH as TH

data LeqProof (m :: Nat) (n :: Nat) where
  LeqProof :: (m <= n) => LeqProof m n

absurdLeq :: LeqProof 1 0 -> Int
absurdLeq prf = case prf of {}

data Tag = TA | TB | TC

$(do x <- TH.newName "x"
     let e = TH.CaseE (TH.VarE x)
               [TH.Match (TH.ConP (TH.mkName "TA") [] []) (TH.NormalB (TH.LitE (TH.IntegerL 7))) []]
     pure [ TH.SigD (TH.mkName "fromTag")
              (TH.AppT (TH.AppT TH.ArrowT (TH.ConT (TH.mkName "Tag"))) (TH.ConT (TH.mkName "Int")))
          , TH.FunD (TH.mkName "fromTag") [TH.Clause [TH.VarP x] (TH.NormalB e) []]
          ])

guardEither :: Either Int Int -> Int
guardEither s
  | Left a <- s = a + 1
  | Right b <- s = b + 2

guardMaybe :: Maybe Int -> Int
guardMaybe s
  | Nothing <- s = 0
  | Just a <- s = a + 10

main :: IO ()
main = do
  let _ = absurdLeq
  print (fromTag TA, guardEither (Left 3), guardEither (Right 4), guardMaybe Nothing, guardMaybe (Just 5))
