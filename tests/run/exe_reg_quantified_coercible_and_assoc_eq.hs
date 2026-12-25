{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}
module Main where

import Data.Coerce (Coercible, coerce)

--------------------------------------------------------------------------------
-- Part 1: Quantified Coercible superclasses (bytes-0.17.5 MonadGet pattern)
--------------------------------------------------------------------------------

class (Monad m, forall a b. Coercible a b => Coercible (m a) (m b)) => MonadGet m where
  getByte :: m Int

newtype Get a = Get { runGet :: [Int] -> (a, [Int]) }

instance Functor Get where
  fmap f (Get g) = Get $ \s -> let (a, s') = g s in (f a, s')

instance Applicative Get where
  pure a = Get $ \s -> (a, s)
  Get gf <*> Get ga = Get $ \s ->
    let (f, s1) = gf s
        (a, s2) = ga s1
    in (f a, s2)

instance Monad Get where
  Get ga >>= k = Get $ \s ->
    let (a, s1) = ga s
    in runGet (k a) s1

instance MonadGet Get where
  getByte = Get $ \xs -> case xs of
    (b : bs) -> (b, bs)
    []       -> (0, [])

newtype StateT s m a = StateT { runStateT :: s -> m (a, s) }

instance Functor m => Functor (StateT s m) where
  fmap f (StateT g) = StateT $ \s -> fmap (\(a, s') -> (f a, s')) (g s)

instance Monad m => Applicative (StateT s m) where
  pure a = StateT $ \s -> pure (a, s)
  StateT gf <*> StateT ga = StateT $ \s -> do
    (f, s1) <- gf s
    (a, s2) <- ga s1
    pure (f a, s2)

instance Monad m => Monad (StateT s m) where
  StateT ga >>= k = StateT $ \s -> do
    (a, s1) <- ga s
    runStateT (k a) s1

instance MonadGet m => MonadGet (StateT s m) where
  getByte = StateT $ \s -> do
    b <- getByte
    pure (b, s)

newtype ExceptT e m a = ExceptT { runExceptT :: m (Either e a) }

instance Functor m => Functor (ExceptT e m) where
  fmap f (ExceptT m) = ExceptT (fmap (fmap f) m)

instance Monad m => Applicative (ExceptT e m) where
  pure a = ExceptT (pure (Right a))
  ExceptT mf <*> ExceptT ma = ExceptT $ do
    ef <- mf
    case ef of
      Left e  -> pure (Left e)
      Right f -> fmap (fmap f) ma

instance Monad m => Monad (ExceptT e m) where
  ExceptT ma >>= k = ExceptT $ do
    ea <- ma
    case ea of
      Left e  -> pure (Left e)
      Right a -> runExceptT (k a)

instance MonadGet m => MonadGet (ExceptT e m) where
  getByte = ExceptT (fmap Right getByte)

newtype Age = Age Int deriving (Eq, Show)

coerceNested :: MonadGet m => m (Maybe Int) -> m (Maybe Age)
coerceNested = coerce

coerceNestedM :: MonadGet m => m (m Int) -> m (m Age)
coerceNestedM = coerce

type GetPair m = (MonadGet m, Monad m)

coerceViaTuple :: GetPair m => m Int -> m Age
coerceViaTuple = coerce

coerceHigherRank :: (forall m. MonadGet m => m Int) -> (forall m. MonadGet m => m Age)
coerceHigherRank x = go x
  where
    go :: forall m. MonadGet m => m Int -> m Age
    go = coerce

class Serial a where
  deserialize :: MonadGet m => m a

instance Serial Int where
  deserialize = getByte

newtype UserId = UserId Int
  deriving stock (Eq, Show)

instance Serial UserId where
  deserialize :: forall m. MonadGet m => m UserId
  deserialize = coerce (deserialize :: m Int)

--------------------------------------------------------------------------------
-- Part 2: Associated type equality refinement & skolem-binding rollback
--------------------------------------------------------------------------------

class Container c where
  type Elem c
  firstElem :: c -> Elem c

instance Container [a] where
  type Elem [a] = a
  firstElem (x : _) = x
  firstElem []      = error "empty"

useElemInt :: (Elem [a] ~ Int) => [a] -> Int
useElemInt xs = firstElem xs + 10

class (Container c, Elem c ~ Int) => IntContainer c
instance IntContainer [Int]

useIntContainer :: IntContainer [a] => [a] -> Int
useIntContainer xs = firstElem xs + 20

-- Multiple default methods with mutually incompatible local associated-type
-- equalities on the same instance skolem `a`.
class HasDefaults c where
  asInt :: (Elem c ~ Int) => c -> Int
  default asInt :: (Container c, Elem c ~ Int) => c -> Int
  asInt xs = firstElem xs + 1

  asBool :: (Elem c ~ Bool) => c -> Bool
  default asBool :: (Container c, Elem c ~ Bool) => c -> Bool
  asBool xs = not (firstElem xs)

  keepLen :: c -> Int
  default keepLen :: c -> Int
  keepLen _ = 0

instance HasDefaults [a] where
  keepLen = length

-- Quantified constraint bodies with mutually incompatible local associated-type
-- equalities on the same outer skolem `a`.
class CheckInt a where
  checkInt :: a -> Int

instance CheckInt Int where
  checkInt x = x * 2

class CheckBool a where
  checkBool :: a -> Bool

instance CheckBool Bool where
  checkBool = not

data ImplPair a where
  ImplPair
    :: (Elem [a] ~ Int => CheckInt a, Elem [a] ~ Bool => CheckBool a)
    => ImplPair a

mkImplPair :: forall a. ImplPair a
mkImplPair = ImplPair

useImplInt :: ImplPair Int -> Int -> Int
useImplInt ImplPair x = checkInt x

useImplBool :: ImplPair Bool -> Bool -> Bool
useImplBool ImplPair b = checkBool b

main :: IO ()
main = do
  let st :: StateT String Get Age
      st = coerce (getByte :: StateT String Get Int)
  print (fst (runGet (runStateT st "ok") [42]))

  let ex :: ExceptT String Get Age
      ex = coerce (getByte :: ExceptT String Get Int)
  print (fst (runGet (runExceptT ex) [7]))

  print (fst (runGet (coerceNested (fmap Just getByte :: Get (Maybe Int))) [9]))
  print (fst (runGet (coerceNestedM (pure getByte :: Get (Get Int)) >>= id) [11]))
  print (fst (runGet (coerceViaTuple getByte :: Get Age) [13]))
  print (fst (runGet (coerceHigherRank getByte :: Get Age) [15]))
  print (fst (runGet (deserialize :: Get UserId) [99]))
  print (fst (runGet (runStateT (deserialize :: StateT Int Get UserId) 5) [101]))

  print (useElemInt ([5, 6] :: [Int]))
  print (useIntContainer ([5, 6] :: [Int]))
  print (asInt ([10] :: [Int]), asBool ([True] :: [Bool]), keepLen ("abc" :: String))
  print (useImplInt mkImplPair 21, useImplBool mkImplPair False)
