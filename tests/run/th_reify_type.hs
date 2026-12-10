{-# LANGUAGE TemplateHaskell #-}
-- reifyType: a value's type, a data constructor's type and a type constructor's kind.
module Main where

import Language.Haskell.TH

data Pair a b = Pair a b

type Wrap = Maybe

type Partial a = Either a

twice :: Int -> Int
twice x = x * 2

$(pure [])

main :: IO ()
main = do
  putStrLn $(reifyType 'twice >>= stringE . pprint)
  putStrLn $(reifyType ''Pair >>= stringE . pprint)
  putStrLn $(reifyType ''Either >>= stringE . pprint)
  putStrLn $(reifyType ''Wrap >>= stringE . pprint)
  putStrLn $(reifyType ''Partial >>= stringE . pprint)
  putStrLn $(recover (stringE "recovered") (reifyType (mkName "noSuchThing") >>= stringE . pprint))
