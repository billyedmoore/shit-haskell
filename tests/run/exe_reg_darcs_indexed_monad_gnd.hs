{-# LANGUAGE GeneralizedNewtypeDeriving, KindSignatures, StandaloneDeriving #-}
module Main where

import Prelude hiding (Monad(..))

-- Regression for darcs (Darcs.Util.IndexedMonad.Monad): a class whose short name
-- is `Monad` (colliding with `Prelude.Monad`) but whose parameter has kind
-- `* -> * -> * -> *` (arity 3, not 1). Standalone GeneralizedNewtypeDeriving must
-- determine its constructor-class arity from the class's actual kind/methods
-- rather than short-circuiting to arity 1 via short-name `is_constructor_class`.
class Monad (m :: * -> * -> * -> *) where
  ireturn :: a -> m s s a
  ibind :: m s1 s2 a -> (a -> m s2 s3 b) -> m s1 s3 b

newtype Base s1 s2 a = Base { runBase :: a }

instance Monad Base where
  ireturn = Base
  ibind (Base x) f = Base (runBase (f x))

newtype TestingEnv m s1 s2 a = TestingEnv { runTestingEnv :: m s1 s2 a }

deriving instance Monad m => Monad (TestingEnv m)

main :: IO ()
main = do
  let res :: TestingEnv Base () () Int
      res = ibind (ireturn 20) (\x -> ireturn (x + 22))
  print (runBase (runTestingEnv res))
