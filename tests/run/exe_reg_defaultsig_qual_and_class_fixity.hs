{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
module Main where

import Prelude hiding ((<>))
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import Data.List.NonEmpty (NonEmpty(..))
import MulClass

--------------------------------------------------------------------------------
-- Bug 1: DefaultSignatures where method or default hides `Pred =>` in a synonym
--------------------------------------------------------------------------------

data Expr
  = Lit Int
  | Add Expr Expr
  deriving (Eq, Show)

type RecurseExprFn m a = Applicative m => (Expr -> m Expr -> m Expr) -> a -> m a

class ExprLike a where
  recurseExpr :: RecurseExprFn m a
  default recurseExpr
    :: (Traversable f, ExprLike a', a ~ f a', Applicative m)
    => (Expr -> m Expr -> m Expr) -> a -> m a
  recurseExpr = traverse . recurseExpr

instance ExprLike Expr where
  recurseExpr f e = f e $ case e of
    Lit n   -> pure (Lit n)
    Add x y -> Add <$> recurseExpr f x <*> recurseExpr f y

instance ExprLike a => ExprLike (NonEmpty a)
instance ExprLike a => ExprLike [a]

-- Also test InstanceSigs when the class method hides `Pred =>` in a synonym.
instance ExprLike a => ExprLike (Maybe a) where
  recurseExpr :: Applicative m => (Expr -> m Expr -> m Expr) -> Maybe a -> m (Maybe a)
  recurseExpr = traverse . recurseExpr

-- Reverse: default signature itself hides `Pred =>` inside a type synonym.
class ExprLikeRev a where
  recurseExprRev :: Applicative m => (Expr -> m Expr -> m Expr) -> a -> m a
  default recurseExprRev
    :: (Traversable f, ExprLikeRev a', a ~ f a')
    => RecurseExprFn m a
  recurseExprRev = traverse . recurseExprRev

instance ExprLikeRev Expr where
  recurseExprRev f e = f e $ case e of
    Lit n   -> pure (Lit n)
    Add x y -> Add <$> recurseExprRev f x <*> recurseExprRev f y

instance ExprLikeRev a => ExprLikeRev (NonEmpty a)

-- Rank-2 synonym hiding both `forall m.` and `Applicative m =>`.
type Rank2RecFn a = forall m. Applicative m => (Expr -> m Expr -> m Expr) -> a -> m a

class ExprLikeR2 a where
  recurseExprR2 :: Rank2RecFn a
  default recurseExprR2
    :: (Traversable f, ExprLikeR2 a', a ~ f a', Applicative m)
    => (Expr -> m Expr -> m Expr) -> a -> m a
  recurseExprR2 = traverse . recurseExprR2

instance ExprLikeR2 Expr where
  recurseExprR2 f e = f e $ case e of
    Lit n   -> pure (Lit n)
    Add x y -> Add <$> recurseExprR2 f x <*> recurseExprR2 f y

instance ExprLikeR2 a => ExprLikeR2 (NonEmpty a)

bumpLit :: Applicative m => Expr -> m Expr -> m Expr
bumpLit (Lit n) _ = pure (Lit (n + 1))
bumpLit _       m = m

collectLits :: Expr -> Const [Int] Expr -> Const [Int] Expr
collectLits (Lit n) _ = Const [n]
collectLits _       m = m

--------------------------------------------------------------------------------
-- Bug 2: Class-body fixity declarations (cross-module and local)
--------------------------------------------------------------------------------

class JoinStr a where
  infixr 6 <+>
  (<+>) :: a -> a -> a

instance JoinStr String where
  a <+> b = "(" ++ a ++ "+" ++ b ++ ")"

-- Cross-module: `x * x <> oc` must parse as `(x * x) <> oc` because `(<>)` is
-- `infixl 7` in `class Mul` and `(*)` is `infixl 7`.
matVecExpr :: Matrix Int -> Vec Int -> Vec Int
matVecExpr x oc = x * x <> oc

assocTyPair :: Int :+: Int :+: String
assocTyPair = (1, (2, "ok"))

main :: IO ()
main = do
  let es :: NonEmpty Expr
      es = Add (Lit 1) (Lit 2) :| [Lit 10]
  print (runIdentity (recurseExpr bumpLit es))
  print (getConst (recurseExpr collectLits es))
  print (runIdentity (recurseExpr bumpLit [Lit 3, Lit 4]))
  print (runIdentity (recurseExpr bumpLit (Just (Lit 5))))
  print (runIdentity (recurseExprRev bumpLit es))
  print (runIdentity (recurseExprR2 bumpLit es))

  let m = Matrix [[1, 2], [3, 4]]
      v = Vec [10, 100]
  -- (m * m) = [[1, 4], [9, 16]]; (m * m) <> [10, 100] = [410, 1690]
  print (matVecExpr m v)
  putStrLn ("a" <+> "b" <+> "c")
  print (combineOp (1 :: Int), assocTyPair)
