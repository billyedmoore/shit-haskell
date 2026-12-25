{-# LANGUAGE MagicHash, PolyKinds, DataKinds, KindSignatures, TypeFamilies, FlexibleInstances, UnliftedNewtypes, ExistentialQuantification, ScopedTypeVariables, RankNTypes, UnboxedTuples, StandaloneKindSignatures, TypeOperators #-}
-- Regression test for RuntimeRep-indexed class instances (ghc-heap / ghc-lib-parser):
-- `HasHeapRep (a :: TYPE rep)` has 9 instances distinguished only by RuntimeRep.
-- `data Box = Box Any` and polymorphic/existential lifted types must resolve cleanly to
-- `TYPE ('BoxedRep 'Lifted)` without overlapping the other 8 RuntimeRep instances.
module Main where

import Data.Kind (Type)
import GHC.Exts
import GHC.IO (IO (..))
import Unsafe.Coerce (unsafeCoerce)

class HasHeapRep (a :: TYPE rep) where
  getClosureTag :: a -> IO String

instance HasHeapRep (a :: TYPE ('BoxedRep 'Lifted)) where
  getClosureTag _ = pure "BoxedRep Lifted"

instance HasHeapRep (a :: TYPE ('BoxedRep 'Unlifted)) where
  getClosureTag _ = pure "BoxedRep Unlifted"

instance Int# ~ a => HasHeapRep (a :: TYPE 'IntRep) where
  getClosureTag x = pure ("IntRep " ++ show (I# x))

instance Word# ~ a => HasHeapRep (a :: TYPE 'WordRep) where
  getClosureTag x = pure ("WordRep " ++ show (W# x))

instance Int64# ~ a => HasHeapRep (a :: TYPE 'Int64Rep) where
  getClosureTag x = pure ("Int64Rep " ++ show (I# (int64ToInt# x)))

instance Word64# ~ a => HasHeapRep (a :: TYPE 'Word64Rep) where
  getClosureTag x = pure ("Word64Rep " ++ show (W# (word64ToWord# x)))

instance Addr# ~ a => HasHeapRep (a :: TYPE 'AddrRep) where
  getClosureTag _ = pure "AddrRep"

instance Float# ~ a => HasHeapRep (a :: TYPE 'FloatRep) where
  getClosureTag x = pure ("FloatRep " ++ show (F# x))

instance Double# ~ a => HasHeapRep (a :: TYPE 'DoubleRep) where
  getClosureTag x = pure ("DoubleRep " ++ show (D# x))

-- Exact ghc-heap pattern: Box holds Any (which is a poly-kinded type family in GHC.Types,
-- instantiated to Type in a data constructor field).
data Box = Box Any

asBox :: a -> Box
asBox x = Box (unsafeCoerce x)

getBoxedClosureTag :: Box -> IO String
getBoxedClosureTag (Box a) = getClosureTag a

-- Existential lifted skolem
data ExBox = forall a. ExBox a

getExClosureTag :: ExBox -> IO String
getExClosureTag (ExBox a) = getClosureTag a

-- Polymorphic lifted skolems with implicit, Type, and explicit TYPE ('BoxedRep 'Lifted) kinds
liftedPoly :: a -> IO String
liftedPoly = getClosureTag

liftedExplicitType :: forall (a :: Type). a -> IO String
liftedExplicitType = getClosureTag

liftedExplicitRep :: forall (a :: TYPE ('BoxedRep 'Lifted)). a -> IO String
liftedExplicitRep = getClosureTag

-- Polymorphic unlifted skolem
unliftedPoly :: forall (a :: UnliftedType). a -> IO String
unliftedPoly = getClosureTag

-- Levity-polymorphic wrapper constrained by HasHeapRep
polyRep :: forall (rep :: RuntimeRep) (a :: TYPE rep). HasHeapRep a => a -> IO String
polyRep = getClosureTag

-- Custom unlifted newtype with standalone kind signature
type MyUnlifted :: UnliftedType
newtype MyUnlifted = MyUnlifted (MutableByteArray# RealWorld)

-- Kind synonym and forall-annotated binder in RuntimeRep-indexed instances
type MyIntRep = 'IntRep
type MyIntType = TYPE MyIntRep

class ShowRep (a :: TYPE rep) where
  showRep :: a -> String

instance ShowRep (a :: TYPE ('BoxedRep 'Lifted)) where
  showRep _ = "syn-lifted"

instance forall (a :: MyIntType). Int# ~ a => ShowRep a where
  showRep x = "syn-int " ++ show (I# x)

main :: IO ()
main = do
  getBoxedClosureTag (asBox (42 :: Int)) >>= putStrLn
  getExClosureTag (ExBox "hello") >>= putStrLn
  liftedPoly True >>= putStrLn
  liftedExplicitType (1 :: Int) >>= putStrLn
  liftedExplicitRep 'x' >>= putStrLn
  polyRep (99 :: Int) >>= putStrLn
  getClosureTag 7# >>= putStrLn
  getClosureTag 8## >>= putStrLn
  getClosureTag (intToInt64# (-9#)) >>= putStrLn
  getClosureTag (wordToWord64# 10##) >>= putStrLn
  getClosureTag nullAddr# >>= putStrLn
  getClosureTag 1.5# >>= putStrLn
  getClosureTag 2.25## >>= putStrLn
  (u1, u2) <- IO (\s -> case newByteArray# 8# s of
    (# s1, mba #) ->
      case getClosureTag mba of
        IO k1 -> case k1 s1 of
          (# s2, r1 #) ->
            case unliftedPoly mba of
              IO k2 -> case k2 s2 of
                (# s3, r2 #) -> (# s3, (r1, r2) #))
  putStrLn u1
  putStrLn u2
  u3 <- IO (\s -> case newByteArray# 8# s of
    (# s1, mba #) ->
      case getClosureTag (MyUnlifted mba) of
        IO k -> k s1)
  putStrLn u3
  putStrLn (showRep "abc")
  putStrLn (showRep 123#)
