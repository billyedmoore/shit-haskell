{-# LANGUAGE TemplateHaskell #-}
module TopFin where

import Data.Maybe (fromMaybe)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax

-- Expression splice that uses addTopDecls to define a helper function and call it.
addHelperAndCall :: Int -> Q Exp
addHelperAndCall v = do
  fn <- newName "topHelper"
  x <- newName "x"
  s <- sigD fn [t| Int -> Int |]
  d <- funD fn [clause [varP x] (normalB [| $(varE x) * 3 + 1 |]) []]
  addTopDecls [s, d]
  [| $(varE fn) v |]

-- Declaration splice that adds extra helper function via addTopDecls and calls it from the returned decl.
declWithAddTop :: Q [Dec]
declWithAddTop = do
  extraFn <- newName "extraHelper"
  y <- newName "y"
  s <- sigD extraFn [t| Int -> Int |]
  d <- funD extraFn [clause [varP y] (normalB [| $(varE y) + 100 |]) []]
  addTopDecls [s, d]
  [d|
    baseVal :: Int
    baseVal = $(varE extraFn) 10
    |]

-- Expression splice that adds two mutually cooperating helpers via two addTopDecls calls.
addTwoDeclsAndCall :: Int -> Q Exp
addTwoDeclsAndCall v = do
  f1 <- newName "stepOne"
  f2 <- newName "stepTwo"
  x <- newName "x"
  s1 <- sigD f1 [t| Int -> Int |]
  d1 <- funD f1 [clause [varP x] (normalB [| $(varE x) * 2 |]) []]
  s2 <- sigD f2 [t| Int -> Int |]
  d2 <- funD f2 [clause [varP x] (normalB [| $(varE f1) $(varE x) + 5 |]) []]
  addTopDecls [s1, d1]
  addTopDecls [s2, d2]
  [| $(varE f2) v |]

-- Finalizers: test LIFO ordering, putQ/getQ interaction, and both addModFinalizer and qAddModFinalizer.
registerFin :: String -> Bool -> Q Exp
registerFin tag emitWarning = do
  xs <- fromMaybe [] <$> (getQ :: Q (Maybe [String]))
  putQ (xs ++ ["splice:" ++ tag])
  let reg = if emitWarning then qAddModFinalizer else addModFinalizer
  reg $ do
    ys <- fromMaybe [] <$> (getQ :: Q (Maybe [String]))
    let ys' = ys ++ ["fin:" ++ tag]
    putQ ys'
    if emitWarning
      then reportWarning ("TH_FIN_ORDER=" ++ show ys')
      else pure ()
  litE (stringL ("ran:" ++ tag))
