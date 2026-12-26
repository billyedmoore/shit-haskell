{-# LANGUAGE FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, TypeFamilies #-}
module Main where

type family V a :: * -> *
type family N a :: *

class Backend b (v :: * -> *) n where
  data Render b v n
  renderDone :: Render b v n -> String

data NullBackend

instance Semigroup (Render NullBackend v n) where
  _ <> _ = NullRender

instance Monoid (Render NullBackend v n) where
  mempty = NullRender

instance Backend NullBackend v n where
  data Render NullBackend v n = NullRender
  renderDone NullRender = "null-render-ok"

class Renderable t b where
  render :: b -> t -> Render b (V t) (N t)

data Seg (v :: * -> *) n = Seg (v n)
type instance V (Seg v n) = v
type instance N (Seg v n) = n

instance Renderable (Seg v n) NullBackend where
  render _ _ = mempty

main :: IO ()
main = putStrLn (renderDone (render (undefined :: NullBackend) (Seg [1 :: Int])))
