{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}
-- Regression test for two Hackage typechecker blockers:
--   1. polysemy-1.9.2.0: `subsume_ = hoistSem $ hoist subsume_ . subsumeUnion` must defer
--      committing to an `INCOHERENT` instance (`Raise r r' => Subsume r r'`) when an in-scope
--      given (or superclass of a given) could match once sibling arguments fix its metas.
--   2. autodocodec-0.7.0.0: `HashMapCodec` / `MapCodec` GADT alternatives with given `Coercible`
--      and `PartialTypeSignatures` wildcards (`Parser (HashMap _ _)`, `coerce a :: HashMap _ _`)
--      must record deferred `Coercible` pairs and resolve nominal-position wildcard metas inside
--      the alternative while local key-class givens are in scope.
module Main where

import Data.Coerce (Coercible, coerce)
import Data.Kind (Type)

-- ============================================================================
-- 1. Polysemy-style Subsume / Raise with INCOHERENT + rank-2 hoistSem / hoist
-- ============================================================================

data Union (r :: [(Type -> Type) -> Type -> Type]) (m :: Type -> Type) a
  = Union Int a

newtype Sem r a = Sem
  { runSem :: forall m. (forall x. Union r (Sem r) x -> m x) -> m a
  }

hoist :: (forall x. m x -> n x) -> Union r m a -> Union r n a
hoist _ (Union tag a) = Union (tag + 1) a

hoistSem
  :: (forall x. Union r (Sem r) x -> Union r' (Sem r') x)
  -> Sem r a
  -> Sem r' a
hoistSem nat (Sem m) = Sem (\k -> m (k . nat))

class Member (e :: (Type -> Type) -> Type -> Type) (r :: [(Type -> Type) -> Type -> Type])
instance {-# OVERLAPPING #-} Member e (e ': r)
instance Member e r => Member e (e' ': r)

class Raise (r :: [(Type -> Type) -> Type -> Type]) (r' :: [(Type -> Type) -> Type -> Type]) where
  raiseTag :: Union r m a -> Union r' m a

instance {-# OVERLAPPING #-} Raise r r where
  raiseTag (Union tag a) = Union (tag + 100) a

instance (r' ~ (e ': r''), Raise r r'') => Raise r r' where
  raiseTag (Union tag a) = Union (tag + 200) a

class Subsume (r :: [(Type -> Type) -> Type -> Type]) (r' :: [(Type -> Type) -> Type -> Type]) where
  subsumeUnion :: Union r m a -> Union r' m a

instance Subsume '[] r where
  subsumeUnion (Union tag a) = Union (tag + 10) a

instance (Member e r', Subsume r r') => Subsume (e ': r) r' where
  subsumeUnion (Union tag a) = Union (tag + 20) a

instance {-# INCOHERENT #-} Raise r r' => Subsume r r' where
  subsumeUnion = raiseTag

subsume_ :: forall r r' a. Subsume r r' => Sem r a -> Sem r' a
subsume_ = hoistSem $ hoist subsume_ . subsumeUnion

class Subsume r r' => SubWrap r r'
instance Subsume r r' => SubWrap r r'

subsumeViaSuper :: forall r r' a. SubWrap r r' => Sem r a -> Sem r' a
subsumeViaSuper = hoistSem $ hoist subsume_ . subsumeUnion

data EffA (m :: Type -> Type) a
data EffB (m :: Type -> Type) a

newtype Id a = Id { unId :: a }

evalSem :: Sem r Int -> (Int, Int)
evalSem (Sem m) = m (\(Union tag a) -> (tag, a))

sampleSem :: Sem '[EffA, EffB] Int
sampleSem = Sem (\k -> k (Union 5 42))

-- ============================================================================
-- 2. Autodocodec-style GADT with Coercible givens + PartialTypeSignatures
-- ============================================================================

type role FakeMap nominal representational
data FakeMap k v = FakeMap [(k, v)]
  deriving (Eq, Show)

newtype Parser a = Parser
  { runParser :: forall (f :: Type -> Type) (r :: Type). (a -> f r) -> f r
  }

runParserId :: Parser a -> a
runParserId p = unId (runParser p Id)

class FromKey k where
  parseKey :: String -> k

class ToKey k where
  renderKey :: k -> String

class FromMap1 f where
  liftParseMap :: (String -> Parser a) -> String -> Parser (f a)

class ToMap1 f where
  liftToMap :: (a -> String) -> f a -> String

instance FromKey k => FromMap1 (FakeMap k) where
  liftParseMap parseVal s =
    let p = parseVal s
    in Parser (\k -> runParser p (\v -> k (FakeMap [(parseKey "k", v)])))

instance ToKey k => ToMap1 (FakeMap k) where
  liftToMap encVal (FakeMap pairs) =
    concatMap (\(k, v) -> renderKey k ++ "=" ++ encVal v ++ ";") pairs

data ValueCodec a b where
  IntCodec :: ValueCodec Int Int
  FakeMapCodec
    :: (FromKey k, ToKey k, Coercible a (FakeMap k v), Coercible b (FakeMap k v))
    => ValueCodec v v
    -> ValueCodec a b

decodeViaCodec :: ValueCodec a b -> String -> Parser b
decodeViaCodec codec s = case codec of
  IntCodec -> Parser (\k -> k (read s))
  FakeMapCodec c ->
    coerce (liftParseMap (decodeViaCodec c) s :: Parser (FakeMap _ _))

encodeViaCodec :: ValueCodec a b -> a -> String
encodeViaCodec codec x = case codec of
  IntCodec -> show x
  FakeMapCodec c ->
    liftToMap (encodeViaCodec c) (coerce x :: FakeMap _ _)

mapLen :: FakeMap k v -> Int
mapLen (FakeMap xs) = length xs

encodeOnlyCoerce :: ValueCodec a b -> a -> Int
encodeOnlyCoerce codec x = case codec of
  IntCodec -> x
  FakeMapCodec (_ :: ValueCodec v v) -> mapLen (coerce x :: FakeMap _ v)

newtype KeyTag = KeyTag String
  deriving (Eq, Show)

instance FromKey KeyTag where
  parseKey = KeyTag

instance ToKey KeyTag where
  renderKey (KeyTag s) = "tag:" ++ s

newtype MyDict = MyDict (FakeMap KeyTag Int)
  deriving (Eq, Show)

mkMapCodec
  :: forall k v a b.
     (FromKey k, ToKey k, Coercible a (FakeMap k v), Coercible b (FakeMap k v))
  => ValueCodec v v
  -> ValueCodec a b
mkMapCodec = FakeMapCodec

myDictCodec :: ValueCodec MyDict MyDict
myDictCodec = mkMapCodec @KeyTag @Int IntCodec

main :: IO ()
main = do
  -- 1. Polysemy subsume_ & superclass variant (reordered effects: Raise cannot solve this!)
  let s1 :: Sem '[EffB, EffA] Int
      s1 = subsume_ sampleSem
      s2 :: Sem '[EffB, EffA] Int
      s2 = subsumeViaSuper sampleSem
  print (evalSem s1)
  print (evalSem s2)

  -- 2. Autodocodec Decode / Encode / coerce-only with PartialTypeSignatures wildcards
  let decoded = runParserId (decodeViaCodec myDictCodec "77")
  print decoded
  putStrLn (encodeViaCodec myDictCodec decoded)
  print (encodeOnlyCoerce myDictCodec (MyDict (FakeMap [(KeyTag "a", 1), (KeyTag "b", 2)])))
