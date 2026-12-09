{-# LANGUAGE TypeFamilies, DerivingVia, StandaloneDeriving, MultiParamTypeClasses, FlexibleInstances #-}
-- DerivingVia for a class applied to leading arguments (vector's
-- `deriving via (UnboxViaPrim Int) instance M.MVector MVector Int`).
import Data.Kind (Type)

class MV (v :: Type -> Type -> Type) a where
  mlen :: v s a -> Int

class V (v :: Type -> Type) a where
  vlen :: v a -> Int

data family MVec s a
data family Vec a

class (V Vec a, MV MVec a) => Unbox a

newtype Via a = Via a
newtype instance MVec s (Via a) = MV_Via [a]
newtype instance Vec (Via a) = V_Via [a]

instance MV MVec (Via a) where
  mlen (MV_Via xs) = length xs
instance V Vec (Via a) where
  vlen (V_Via xs) = length xs

newtype instance MVec s Int = MV_Int [Int]
newtype instance Vec Int = V_Int [Int]
deriving via (Via Int) instance MV MVec Int
deriving via (Via Int) instance V Vec Int
instance Unbox Int

size :: Unbox a => Vec a -> Int
size = vlen

class Render tag a where
  render :: tag -> a -> String

data Loud = Loud

instance Render Loud Int where
  render _ n = show n ++ "!"

newtype Age = Age Int
  deriving (Render Loud) via Int


main :: IO ()
main = do
  print (mlen (MV_Int [1,2,3] :: MVec () Int))
  print (size (V_Int [1,2]))
  putStrLn (render Loud (Age 4))
