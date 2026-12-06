{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
module Main where

data Scope = User | System

newtype Inner (s :: Scope) a = Inner a

instance Eq a => Eq (Inner 'User a) where
  Inner x == Inner y = x == y

instance Eq (Inner 'System Int) where
  Inner x == Inner y = x == y

newtype Cmd (s :: Scope) a = Cmd (Inner s a)

deriving newtype instance Eq a => Eq (Cmd 'User a)
deriving newtype instance (a ~ Int) => Eq (Cmd 'System a)

newtype PairWrap a = PairWrap (Int, a)
deriving newtype instance Eq a => Eq (PairWrap a)

newtype ViaPair a b = ViaPair (a, b)
deriving via (a, b) instance (Eq a, Eq b) => Eq (ViaPair a b)

eqSys :: (a ~ Int) => Cmd 'System a -> Cmd 'System a -> Bool
eqSys x y = x == y

main :: IO ()
main = do
  print (Cmd (Inner "hi") == (Cmd (Inner "hi") :: Cmd 'User String))
  print (eqSys (Cmd (Inner 5)) (Cmd (Inner 5)))
  print (eqSys (Cmd (Inner 5)) (Cmd (Inner 6)))
  print (PairWrap (1, "a") == PairWrap (1, "a"))
  print (PairWrap (1, "a") == PairWrap (2, "a"))
  print (ViaPair (3 :: Int, True) == ViaPair (3, True))
  print (ViaPair (3 :: Int, True) == ViaPair (3, False))
