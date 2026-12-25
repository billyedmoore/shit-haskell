{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RankNTypes #-}
-- Regression for aeson FromJSONKeyCoerce pattern: nested GADT Coercible givens
-- where the outer scrutinee type variable is only unified in a subsequent branch.
module Main where

import Data.Coerce (Coercible, coerce)
import Data.Type.Coercion (Coercion(..))

newtype Key = Key String deriving (Show)
newtype MyKey = MyKey String deriving (Show)

data FromKey a where
  FromKeyCoerce :: Coercible String a => FromKey a
  FromKeyText   :: (String -> a) -> FromKey a

class HasFromKey a where
  fromKey :: FromKey a

instance HasFromKey MyKey where
  fromKey = FromKeyCoerce

newtype Wrapper v = Wrapper v

coercionToString :: Maybe (Coercion Key String)
coercionToString = Just Coercion

coercionToWrap :: forall v. Maybe (Coercion (Wrapper v) v)
coercionToWrap = Just Coercion

decodeKey :: forall k. HasFromKey k => Key -> k
decodeKey raw = case fromKey of
  FromKeyCoerce -> case coercionToString of
    Nothing       -> text coerce raw
    Just Coercion -> case coercionToWrap of
      Nothing       -> text coerce raw
      Just Coercion -> uc raw
  FromKeyText f -> text f raw
  where
    uc :: Coercible Key k => Key -> k
    uc = coerce
    text f (Key s) = f s

main :: IO ()
main = print (decodeKey (Key "ok") :: MyKey)
