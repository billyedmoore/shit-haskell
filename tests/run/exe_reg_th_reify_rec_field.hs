{-# LANGUAGE TemplateHaskell #-}
module Main where

import Language.Haskell.TH

data Opts = Opts { optFlag :: Bool, optCount :: Int }

$(return [])

main :: IO ()
main = putStrLn $(do
    TyConI (DataD _ _ _ _ [RecC _ fields] _) <- reify ''Opts
    let fnames = [n | (n, _, _) <- fields]
    tys <- mapM (\n -> do VarI _ t _ <- reify n; return t) fnames
    boolT <- [t| Opts -> Bool |]
    intT  <- [t| Opts -> Int |]
    let ok = tys == [boolT, intT]
    litE (stringL (if ok then "rec-field-reify-ok" else "mismatch: " ++ show tys)))
