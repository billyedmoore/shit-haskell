{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Name(..), NameFlavour(..))

data Pair a b = MkPair a b

$(return [])

main :: IO ()
main = do
  let res = $(do
        TyConI (DataD _ _ bndrs _ [NormalC _ [(_, VarT a), (_, VarT b)]] _) <- reify ''Pair
        let bNames = [case bndr of PlainTV n _ -> n; KindedTV n _ _ -> n | bndr <- bndrs]
            isNameU (Name _ (NameU _)) = True
            isNameU _ = False
            ok = all isNameU bNames
                 && isNameU a
                 && isNameU b
                 && bNames == [a, b]
        [| ok |]
        )
  print res
