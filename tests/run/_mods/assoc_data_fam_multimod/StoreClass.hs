{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TypeFamilies #-}

module StoreClass
  ( Store(type Box, putBox, getBox)
  , Box(..)
  ) where

class Store a where
  data Box a
  putBox :: a -> Box a
  getBox :: Box a -> a
