{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
module ReqTyDefs
  ( T_a (..)
  , T_ds (..)
  , KnownTag (..)
  , rawReply
  , ShowSpaceBetween (..)
  , ShowParenthesis (..)
  , CssShow (..)
  ) where

import Data.Kind (Type)

-- Pattern 1 (danecheck): type constructors whose data constructors have different names.
data T_a = MkTA
data T_ds = MkTDS

class KnownTag a where
  tagName :: String

instance KnownTag T_a where
  tagName = "A"

instance KnownTag T_ds where
  tagName = "DS"

rawReply :: forall a -> KnownTag a => String -> String
rawReply a host = tagName @a ++ ":" ++ host

-- Pattern 2 (css-parser): multi-parameter type classes with visible forall methods.
class ShowSpaceBetween (a :: Type) (b :: Type) where
  cssSpace :: forall aa -> forall bb -> (aa ~ a, bb ~ b) => String

class ShowParenthesis (parent :: Type) (this :: Type) where
  left :: forall pp -> forall tt -> (pp ~ parent, tt ~ this) => String
  right :: forall pp -> forall tt -> (pp ~ parent, tt ~ this) => String

class CssShow a where
  toCssText :: a -> String
