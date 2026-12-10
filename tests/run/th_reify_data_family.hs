{-# LANGUAGE TemplateHaskell #-}
-- reify of an imported data-family instance's constructor ('C1), then of its parent family
-- (aeson's mkToJSON / th-abstraction's reifyDatatype), and of an imported plain constructor.
module Main where

import FamTypes
import Language.Haskell.TH

main :: IO ()
main = do
  putStrLn $(do
    DataConI n _ parent <- reify 'C1
    FamilyI (DataFamilyD fam _ _) insts <- reify parent
    let conNames d = case d of
          DataInstD _ _ _ _ cs _ -> [nameBase c | NormalC c _ <- cs]
          NewtypeInstD _ _ _ _ c _ -> case c of { RecC c' _ -> [nameBase c']; NormalC c' _ -> [nameBase c']; _ -> [] }
          _ -> []
    stringE (show (nameBase n, nameBase parent, nameBase fam, map conNames insts)))
  putStrLn $(do
    DataConI n _ parent <- reify 'NC
    stringE (show (nameBase n, nameBase parent)))
  putStrLn $(do
    DataConI n _ parent <- reify 'Plain
    TyConI (DataD _ _ _ _ cons _) <- reify parent
    stringE (show (nameBase n, nameBase parent, length cons)))
