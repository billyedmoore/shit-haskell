{-# LANGUAGE RecursiveDo #-}
module Main where
import Control.Monad.Fix (MonadFix(..))

newtype CountM a = CountM { runCountM :: (Int, a) }

instance Functor CountM where
  fmap f (CountM (c, a)) = CountM (c, f a)

instance Applicative CountM where
  pure a = CountM (0, a)
  CountM (c1, f) <*> CountM (c2, a) = CountM (c1 + c2, f a)

instance Monad CountM where
  CountM (c1, a) >>= k =
    let CountM (c2, b) = k a
    in CountM (c1 + c2, b)

instance MonadFix CountM where
  mfix f =
    let ~(c, a) = runCountM (f a)
    in CountM (c + 1, a)

testMdo :: CountM (Int, [Int], [Int], Int)
testMdo = mdo
  a <- pure 10
  xs <- pure (a : take 3 ys)
  ys <- pure (20 : take 3 xs)
  z <- pure (sum xs + sum ys)
  pure (a, xs, ys, z)

testNoRec :: CountM Int
testNoRec = mdo
  x <- pure 3
  y <- pure (x + 4)
  pure (x * y)

main :: IO ()
main = do
  print (runCountM testMdo)
  print (runCountM testNoRec)
