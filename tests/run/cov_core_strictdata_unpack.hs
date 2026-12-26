{-# LANGUAGE StrictData, ScopedTypeVariables #-}
module Main where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Word (Word64)

data StrictRec = StrictRec
  { srInt    :: {-# UNPACK #-} !Int
  , srDouble :: {-# UNPACK #-} !Double
  , srWord   :: {-# UNPACK #-} !Word64
  , srLazy   :: ~String
  } deriving Show

data Nested = Nested
  { nPair :: {-# UNPACK #-} !StrictRec
  , nTag  :: !Int
  } deriving Show

data SumUnpack
  = SUInt {-# UNPACK #-} !Int {-# UNPACK #-} !Double
  | SUOther ~Int
  deriving Show

catchErr :: forall a. a -> IO String
catchErr x = do
  r <- try (evaluate x) :: IO (Either ErrorCall a)
  pure (either (const "BOTTOM") (const "OK") r)

main :: IO ()
main = do
  let r = StrictRec 10 2.5 999 (error "lazy-field")
  print (srInt r, srDouble r, srWord r)
  catchErr (StrictRec (error "strict-int") 1.0 0 "ok") >>= putStrLn
  catchErr (Nested (StrictRec 1 2.0 3 "ok") (error "strict-tag")) >>= putStrLn
  let n = Nested (StrictRec 7 3.25 42 "nested") 8
  print n
  let s1 = SUInt 5 1.5
      s2 = SUOther (error "lazy-sum")
  print s1
  catchErr s2 >>= putStrLn
  catchErr (SUInt (error "strict-sum") 0.0) >>= putStrLn
