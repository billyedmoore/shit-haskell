{-# LANGUAGE Haskell2010, GeneralizedNewtypeDeriving #-}
-- config-ini: newtype deriving through a type synonym that the eta-reduction would leave
-- partially applied, and a synonym whose inferred kind has a `(->) s` argument.
newtype ExceptT e m a = ExceptT { runExceptT :: m (Either e a) }

instance Functor m => Functor (ExceptT e m) where
  fmap f (ExceptT m) = ExceptT (fmap (fmap f) m)

instance Monad m => Applicative (ExceptT e m) where
  pure = ExceptT . return . Right
  ExceptT mf <*> ExceptT mx = ExceptT (mf >>= either (return . Left) (\f -> fmap (fmap f) mx))

instance Monad m => Monad (ExceptT e m) where
  ExceptT m >>= k = ExceptT (m >>= either (return . Left) (runExceptT . k))

type StParser s a = ExceptT String ((->) s) a

newtype P a = P (StParser Int a)
  deriving (Functor, Applicative, Monad)

type Fn s = (->) s

newtype Wrap f a = Wrap (f a)

ask' :: P Int
ask' = P (ExceptT Right)

failP :: String -> P a
failP e = P (ExceptT (const (Left e)))

runP :: P a -> Int -> Either String a
runP (P m) = runExceptT m

applyW :: Wrap (Fn Int) Int -> Int
applyW (Wrap f) = f 20

main :: IO ()
main = do
  print (runP (fmap (+ 1) ask') 41)
  print (runP (do { x <- ask'; y <- pure 2; return (x * y) }) 21)
  print (runP (ask' >>= \x -> if x > 0 then failP "positive" else pure x) 5)
  print (applyW (Wrap (* 2)))
