{-# LANGUAGE DataKinds, GADTs, KindSignatures, LambdaCase, MonoLocalBinds #-}
module Main where

import Data.Kind (Type)

data Ext = Open | Closed

data MaybeO (e :: Ext) a where
  JustO    :: a -> MaybeO 'Open a
  NothingO :: MaybeO 'Closed a

data Graph (e :: Ext) (x :: Ext) :: Type where
  GNil  :: Graph 'Open 'Open
  GUnit :: Int -> Graph 'Open 'Open
  GMany :: MaybeO e Int -> Int -> MaybeO x Int -> Graph e x

renameClosed :: Graph 'Closed 'Closed -> Maybe (Graph 'Closed 'Closed)
renameClosed g = renameGraph g
  where
    renameMaybe :: MaybeO n Int -> Maybe (MaybeO n Int)
    renameMaybe (JustO x) = Just (JustO (x + 1))
    renameMaybe NothingO  = Just NothingO

    renameGraph = \case
      GNil -> Just GNil
      GUnit n -> Just (GUnit (n + 1))
      GMany m1 b m2 -> GMany <$> renameMaybe m1 <*> Just (b + 1) <*> renameMaybe m2

showGraph :: Graph e x -> Int
showGraph = \case
  GNil -> 0
  GUnit n -> n
  GMany _ b _ -> b

main :: IO ()
main = case renameClosed (GMany NothingO 41 NothingO) of
  Just g  -> print (showGraph g)
  Nothing -> putStrLn "fail"
