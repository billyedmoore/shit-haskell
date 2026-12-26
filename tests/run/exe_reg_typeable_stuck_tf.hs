{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
-- Regression test for diagrams-lib `Diagrams.TwoD.Model.showTrace`:
-- `typeable_evidence` must not treat an unreduced non-data type family
-- application (`N t0`) as a generative TyCon and decompose `Typeable (N t0)`
-- into `Typeable N` + `Typeable t0`.
module Main where

import Data.Typeable (Typeable, typeOf)

data QDiagram b v n m = QD n
data V2 a = V2 a a
data Any = Any

type family V a :: * -> *
type family N a :: *
type instance V (QDiagram b v n m) = v
type instance N (QDiagram b v n m) = n

class TrailLike t where
  mkCircle :: (V t ~ V2, N t ~ n) => n -> t

instance TrailLike (QDiagram b V2 n Any) where
  mkCircle = QD

class HasStyle a where
  tagStyle :: String -> a -> a

instance HasStyle (QDiagram b v n m) where
  tagStyle _ = id

circle :: (TrailLike t, V t ~ V2, N t ~ n) => n -> t
circle = mkCircle

fc :: (V a ~ V2, N a ~ n, Typeable n, HasStyle a) => n -> a -> a
fc _ x = tagStyle "fc" x

lw :: (N a ~ n, Typeable n, HasStyle a) => n -> a -> a
lw _ x = tagStyle "lw" x

atPoints :: [t] -> t
atPoints = head

showTrace :: (Typeable n) => n -> QDiagram b V2 n Any -> (String, QDiagram b V2 n Any)
showTrace sz _d = (show (typeOf sz), atPoints (repeat pt))
  where
    pt = lw sz (fc sz (circle sz))

data NonTypeableBackend = NTB

main :: IO ()
main = do
  let (tyName, QD n) = showTrace (42 :: Int) (QD 0 :: QDiagram NonTypeableBackend V2 Int Any)
  putStrLn (tyName ++ ":" ++ show n)
