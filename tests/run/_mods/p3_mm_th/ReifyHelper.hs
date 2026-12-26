{-# LANGUAGE TemplateHaskell, TypeFamilies #-}
module ReifyHelper where

import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addTopDecls, getQ, putQ)

data SampleData a = SD1 a | SD2 Int String
newtype SampleNewtype = SN Int
type SampleSyn a = (a, Int)

class SampleClass a where
  sampleMethod :: a -> Int

instance SampleClass Int where
  sampleMethod = (+ 1)

type family SampleTF a
type instance SampleTF Int = Bool

sampleVal :: Int -> Int
sampleVal n = n + 10

inspectTag :: Info -> String
inspectTag (TyConI (DataD {}))        = "data"
inspectTag (TyConI (NewtypeD {}))     = "newtype"
inspectTag (TyConI (TySynD {}))       = "tysyn"
inspectTag (ClassI {})                = "class"
inspectTag (FamilyI (OpenTypeFamilyD {}) _) = "tf"
inspectTag (VarI {})                  = "var"
inspectTag (DataConI {})              = "datacon"
inspectTag _                          = "other"

recordAndAdd :: Q Exp
recordAndAdd = do
  putQ ("stored-via-putQ" :: String)
  n <- newName "addedByTH"
  addTopDecls
    [ SigD n (ConT ''Int)
    , FunD n [Clause [] (NormalB (LitE (IntegerL 777))) []]
    ]
  pure (VarE n)

inspectAll :: Q Exp
inspectAll = do
  tags <- mapM (fmap inspectTag . reify)
    [ ''SampleData
    , ''SampleNewtype
    , ''SampleSyn
    , ''SampleClass
    , ''SampleTF
    , 'sampleVal
    , 'SD1
    ]
  hasInt  <- isInstance ''SampleClass [ConT ''Int]
  hasBool <- isInstance ''SampleClass [ConT ''Bool]
  insts   <- reifyInstances ''SampleClass [ConT ''Int]
  mq      <- getQ :: Q (Maybe String)
  let summary = unwords tags ++ "|" ++ show hasInt ++ "|" ++ show hasBool ++ "|" ++ show (length insts) ++ "|" ++ show mq
  pure (LitE (StringL summary))
