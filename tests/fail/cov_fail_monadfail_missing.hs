module Main where
newtype PureM a = PureM a
instance Functor PureM where fmap f (PureM x) = PureM (f x)
instance Applicative PureM where
  pure = PureM
  PureM f <*> PureM x = PureM (f x)
instance Monad PureM where
  PureM x >>= k = k x
bad :: PureM Int
bad = do
  Just x <- PureM (Just 1)
  pure x
main :: IO ()
main = pure ()
