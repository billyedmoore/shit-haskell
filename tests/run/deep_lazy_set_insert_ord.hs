module Main where

import Control.Monad (forM_)
import Control.Monad.ST (runST)
import Data.STRef (modifySTRef, newSTRef, readSTRef)
import qualified Data.Set as S

data Scope = PrefixScope | LocalScope | GlobalScope
  deriving (Eq, Ord, Show)

data Props = Props
  { pExported :: Bool
  , pReadonly :: Bool
  , pInteger :: Bool
  , pArray :: Bool
  , pAssoc :: Bool
  } deriving (Eq, Ord, Show)

data Val = UnknownVal | UnsetVal | KnownVal Int Props
  deriving (Eq, Ord, Show)

data Dep
  = DepState Scope String Val
  | DepProps Scope String Props
  | DepFunc String (S.Set Int)
  | DepRec Int Bool
  | DepExit (S.Set Int)
  deriving (Eq, Ord, Show)

mkDep :: Int -> Dep
mkDep i =
  case i `mod` 5 of
    0 -> DepState GlobalScope ("v" ++ show (i `mod` 13)) (KnownVal (i `mod` 7) (Props True False (even i) False False))
    1 -> DepProps LocalScope ("p" ++ show (i `mod` 11)) (Props False True False (even i) False)
    2 -> DepFunc ("f" ++ show (i `mod` 9)) (S.singleton (i `mod` 5))
    3 -> DepRec (i `mod` 17) (even i)
    _ -> DepExit (S.singleton (i `mod` 23))

buildLazy :: Int -> S.Set Dep
buildLazy n = runST $ do
  ref <- newSTRef S.empty
  forM_ [1 .. n] $ \i ->
    modifySTRef ref (S.insert (mkDep i))
  readSTRef ref

main :: IO ()
main = do
  let s = buildLazy 10000
  print (S.size s)
  print (S.member (mkDep 42) s)
  print (S.member (mkDep 9999) s)
