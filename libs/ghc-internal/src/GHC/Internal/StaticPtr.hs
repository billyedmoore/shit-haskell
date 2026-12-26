{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash                 #-}
{-# LANGUAGE UnboxedTuples             #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  GHC.Internal.StaticPtr
-- Copyright   :  (C) 2014 I/O Tweag
-- License     :  see libraries/base/LICENSE
--
-- Maintainer  :  ghc-devs@haskell.org
-- Stability   :  internal
-- Portability :  non-portable (GHC Extensions)
--
-- Symbolic references to values.
--
-- References to values are usually implemented with memory addresses, and this
-- is practical when communicating values between the different pieces of a
-- single process.
--
-- When values are communicated across different processes running in possibly
-- different machines, though, addresses are no longer useful since each
-- process may use different addresses to store a given value.
--
-- To solve such concern, the references provided by this module offer a key
-- that can be used to locate the values on each process. Each process maintains
-- a global table of references which can be looked up with a given key. This
-- table is known as the Static Pointer Table. The reference can then be
-- dereferenced to obtain the value.
--
-- The various communicating processes need to agree on the keys used to refer
-- to the values in the Static Pointer Table, or lookups will fail. Only
-- processes launched from the same program binary are guaranteed to use the
-- same set of keys.
--
-----------------------------------------------------------------------------

module GHC.Internal.StaticPtr
  ( StaticPtr
  , deRefStaticPtr
  , StaticKey
  , staticKey
  , unsafeLookupStaticPtr
  , StaticPtrInfo(..)
  , staticPtrInfo
  , staticPtrKeys
  , IsStatic(..)
  , mkStaticPtr#
  ) where

import GHC.Internal.Data.Typeable       (Typeable)
import GHC.Internal.Base
import GHC.Internal.Fingerprint     (Fingerprint(..), fingerprintString)
import GHC.Internal.IORef           (IORef, newIORef, readIORef, atomicModifyIORef')
import GHC.Internal.IO.Unsafe       (unsafePerformIO)
import GHC.Internal.Unsafe.Coerce   (unsafeCoerce)
import GHC.Internal.Word            (Word64(..))
import GHC.Internal.Text.Show


-- | A reference to a value of type @a@.
data StaticPtr a = StaticPtr Word64# Word64# -- The flattened Fingerprint is
                                             -- convenient in the compiler.
                             StaticPtrInfo a

data SomeStaticPtr = forall a. SomeStaticPtr (StaticPtr a)

{-# NOINLINE sptTable #-}
sptTable :: IORef [(StaticKey, SomeStaticPtr)]
sptTable = unsafePerformIO (newIORef [])

sptInsert :: StaticKey -> StaticPtr a -> StaticPtr a
sptInsert k sp = unsafePerformIO $ do
    atomicModifyIORef' sptTable (\xs -> (insertKey k (SomeStaticPtr sp) xs, ()))
    return sp
  where
    insertKey key val [] = [(key, val)]
    insertKey key val (kv@(k', _) : rest)
      | key == k' = kv : rest
      | otherwise = kv : insertKey key val rest

-- | Dereferences a static pointer.
deRefStaticPtr :: StaticPtr a -> a
deRefStaticPtr (StaticPtr _ _ _ v) = v

-- | A key for 'StaticPtr's that can be serialized and used with
-- 'unsafeLookupStaticPtr'.
type StaticKey = Fingerprint

-- | The 'StaticKey' that can be used to look up the given 'StaticPtr'.
staticKey :: StaticPtr a -> StaticKey
staticKey (StaticPtr w0 w1 _ _) = Fingerprint (W64# w0) (W64# w1)

-- | Looks up a 'StaticPtr' by its 'StaticKey'.
--
-- If the 'StaticPtr' is not found returns @Nothing@.
--
-- This function is unsafe because the program behavior is undefined if the type
-- of the returned 'StaticPtr' does not match the expected one.
--
unsafeLookupStaticPtr :: StaticKey -> IO (Maybe (StaticPtr a))
unsafeLookupStaticPtr k = do
    xs <- readIORef sptTable
    return (go xs)
  where
    go [] = Nothing
    go ((k', SomeStaticPtr sp) : rest)
      | k == k'   = Just (unsafeCoerce sp)
      | otherwise = go rest

-- | A class for things buildable from static pointers.
--
-- GHC wraps each use of the 'static' keyword with
-- 'fromStaticPtr'. Because the 'static' keyword requires its argument
-- to be an instance of 'Typeable', 'fromStaticPtr' carries a
-- 'Typeable' constraint as well.
class IsStatic p where
    fromStaticPtr :: Typeable a => StaticPtr a -> p a

-- | @since base-4.9.0.0
instance IsStatic StaticPtr where
    fromStaticPtr = id

-- | Compiler support (hsc): the value of @static e@, the module's @n@th static form, at
-- @(line, col)@. The key is GHC's: the fingerprint of @unit:module:n@.
mkStaticPtr# :: (IsStatic p, Typeable a) => [Char] -> [Char] -> Int -> Int -> Int -> a -> p a
mkStaticPtr# unit modl n line col v
  | key@(Fingerprint (W64# w0) (W64# w1)) <- fingerprintString (unit ++ ":" ++ modl ++ ":" ++ show n)
  = fromStaticPtr (sptInsert key (StaticPtr w0 w1 (StaticPtrInfo unit modl (line, col)) v))

-- | Miscellaneous information available for debugging purposes.
data StaticPtrInfo = StaticPtrInfo
    { -- | Package key of the package where the static pointer is defined
      spInfoUnitId  :: String
      -- | Name of the module where the static pointer is defined
    , spInfoModuleName :: String
      -- | Source location of the definition of the static pointer as a
      -- @(Line, Column)@ pair.
    , spInfoSrcLoc     :: (Int, Int)
    }
  deriving Show -- ^ @since base-4.8.0.0

-- | 'StaticPtrInfo' of the given 'StaticPtr'.
staticPtrInfo :: StaticPtr a -> StaticPtrInfo
staticPtrInfo (StaticPtr _ _ n _) = n

-- | A list of all known keys.
staticPtrKeys :: IO [StaticKey]
staticPtrKeys = do
    xs <- readIORef sptTable
    return (map (\(k, _) -> k) xs)
{-# NOINLINE staticPtrKeys #-}
