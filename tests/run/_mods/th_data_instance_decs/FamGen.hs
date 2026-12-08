{-# LANGUAGE TemplateHaskell, TypeFamilies #-}
module FamGen where

import Language.Haskell.TH

data family Box a

class Container f where
  data Elem f
  wrap :: Int -> Elem f
  unwrapE :: Elem f -> Int

-- Data and newtype instances built from Template Haskell syntax, as vector-th-unbox's
-- derivingUnbox does.
boxes :: Q [Dec]
boxes = do
  x <- newName "x"
  let int = ConT ''Int
      bang = Bang NoSourceUnpackedness NoSourceStrictness
      boxOf t = AppT (ConT ''Box) t
  pure
    [ NewtypeInstD [] Nothing (boxOf int) Nothing (NormalC (mkName "BoxInt") [(bang, int)]) [DerivClause Nothing [ConT ''Show]]
    , DataInstD [] Nothing (boxOf (ConT ''Bool)) Nothing
        [NormalC (mkName "BoxNo") [], NormalC (mkName "BoxYes") [(bang, ConT ''Char)]]
        [DerivClause Nothing [ConT ''Show, ConT ''Eq]]
    , NewtypeInstD [] Nothing (boxOf (AppT ListT (VarT x))) Nothing
        (RecC (mkName "BoxList") [(mkName "unBoxList", bang, AppT ListT (VarT x))]) []
    , InstanceD Nothing [] (AppT (ConT ''Container) (ConT ''Bool))
        [ NewtypeInstD [] Nothing (AppT (ConT ''Elem) (ConT ''Bool)) Nothing (NormalC (mkName "ElemBool") [(bang, int)]) []
        , FunD 'wrap [Clause [] (NormalB (ConE (mkName "ElemBool"))) []]
        , FunD 'unwrapE [Clause [ConP (mkName "ElemBool") [] [VarP x]] (NormalB (VarE x)) []]
        ]
    ]

-- The same through a declaration quotation.
quoted :: Q [Dec]
quoted =
  [d|
    newtype instance Box Double = BoxDouble Double deriving Show
    data instance Box (Maybe a) = BoxNothing | BoxJust a
    instance Container Char where
      newtype Elem Char = ElemChar Int
      wrap = ElemChar . (* 2)
      unwrapE (ElemChar n) = n
    |]
