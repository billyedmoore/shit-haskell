{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
-- Regression test for `agda-language-server` (`Server.hs:125`) + `lsp` (`requestHandler`):
-- A top-level `forall (m :: Method ClientToServer Request) f.` binder with an applied
-- data kind must preserve its kind annotation on occurrences of `m` so that a kind-indexed
-- closed type family `Handler f m` reduces even when instantiated with a kind-polymorphic
-- promoted constructor such as `'Method_Custom "agda"`.
module Main where

import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import GHC.TypeLits (Symbol)

data MessageDirection = ClientToServer | ServerToClient
data MessageKind = Request | Notification

data Method :: MessageDirection -> MessageKind -> Type where
  Method_Hover :: Method ClientToServer Request
  Method_Custom :: Symbol -> Method f t

data SMethod :: forall f t. Method f t -> Type where
  SMethod_Hover :: SMethod 'Method_Hover
  SMethod_Custom :: Proxy s -> SMethod ('Method_Custom s)

data Req (m :: Method f Request) = Req String

type Handler :: forall f t. (Type -> Type) -> Method f t -> Type
type family Handler m meth where
  Handler m (meth :: Method _f Request) = Req meth -> (String -> m ()) -> m ()
  Handler m (meth :: Method _f Notification) = m ()

data Handlers m = Handlers (m ())

requestHandler ::
  forall (meth :: Method ClientToServer Request) m.
  Monad m =>
  SMethod meth ->
  Handler m meth ->
  Handlers m
requestHandler _ h = Handlers (h (Req "hi") (\_ -> return ()))

customMethod :: SMethod ('Method_Custom "agda")
customMethod = SMethod_Custom (Proxy @"agda")

mySend :: Monad m => String -> m String
mySend s = return (s ++ "!")

handlers :: Handlers IO
handlers =
  requestHandler customMethod $ \req responder -> do
    let Req s = req
    r <- mySend s
    responder r

class TagMeth (m :: Method f t) where
  tagMeth :: Proxy m -> String

instance TagMeth ('Method_Custom "agda") where
  tagMeth _ = "agda"

useTag :: forall f t (m :: Method f t). TagMeth m => Proxy m -> String
useTag _ = tagMeth @f @t @m Proxy

-- Stuck closed type family equality with kind-annotated vs bare `forall` variables (`row-types`).
data Wrap (r :: Method f t) = Wrap String

type family WrapId (r :: Method f t) :: Method f t where
  WrapId r = r

data Boxed (r :: Method f t) = Boxed String

rebox :: forall f t (r :: Method f t). Boxed (WrapId r) -> Boxed (WrapId r)
rebox x = x

-- Given family equality with kind-annotated `forall` binder firing on a GADT constructor (`lsp-types`).
type family TMessage (m :: Method f t) :: Type

data TNotificationMessage (m :: Method f Notification) = TNotificationMessage (SMethod m) String

data FromServerMessage where
  FromServerMess :: forall t (m :: Method ServerToClient t). SMethod m -> TMessage m -> FromServerMessage

fromServerNot ::
  forall (m :: Method ServerToClient Notification).
  TMessage m ~ TNotificationMessage m =>
  TNotificationMessage m ->
  FromServerMessage
fromServerNot m@(TNotificationMessage meth _) = FromServerMess meth m

type instance TMessage ('Method_Custom "not" :: Method ServerToClient Notification) =
  TNotificationMessage ('Method_Custom "not" :: Method ServerToClient Notification)

main :: IO ()
main = do
  let Handlers act = handlers
  act
  putStrLn (useTag (Proxy @('Method_Custom "agda")))
  let Boxed s = rebox @ClientToServer @Request @('Method_Custom "agda") (Boxed "reboxed")
  putStrLn s
  case fromServerNot @('Method_Custom "not") (TNotificationMessage (SMethod_Custom (Proxy @"not")) "ok") of
    FromServerMess _ _ -> putStrLn "notified"

