{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeOperators #-}
-- Kind signatures in list/promoted-list/deriving syntax, forall in deriving/via,
-- and '!' / '.' as infix type operators under TypeOperators.
module Main where

import Data.Kind (Constraint, Type)

type IntList = [Int :: Type]

data Proxy (a :: k) = Proxy deriving (Show)

type PromotedList = Proxy '[Int :: Type, Bool :: Type]

type a ! b = Either a b
type a . b = (a, b)

class C a b where
  cTag :: a -> b -> String
  cTag _ _ = "default-C"

data D a = D
  deriving (forall x. C x, Show :: Type -> Constraint)

class Label a where
  labelOf :: a -> String

newtype BaseWrap a = BaseWrap a

instance Show a => Label (BaseWrap a) where
  labelOf (BaseWrap x) = "via:" ++ show x

newtype Tagged a b = Tagged a

deriving via forall a. BaseWrap a instance forall b. Show a => Label (Tagged a b)

mkPair :: (Int ! Bool) . IntList
mkPair = (Right True, [1, 2, 3])

main :: IO ()
main = do
  print mkPair
  print (Proxy :: PromotedList)
  putStrLn (cTag (42 :: Int) (D :: D Bool))
  print (D :: D Int)
  putStrLn (labelOf (Tagged (99 :: Int) :: Tagged Int Bool))
