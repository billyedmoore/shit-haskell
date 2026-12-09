{-# LANGUAGE FlexibleInstances, UndecidableInstances, TypeFamilies, MultiParamTypeClasses, AllowAmbiguousTypes, FlexibleContexts #-}
-- A wanted whose unknown only a superclass equality fixes (pvar's `pokePrim` under a given
-- `MonadPrim s m`): it is still solved, by the instance, when nothing else decides it.
import Data.Kind (Type)
import Data.IORef

type family St (m :: Type -> Type)
type instance St IO = ()

class (Monad m, s ~ St m) => MP s m
instance (Monad m, s ~ St m) => MP s m

poke :: MP s m => IORef Int -> Int -> m ()
poke _ _ = return ()

run :: MP s m => IORef Int -> Int -> m Int
run r x = do
  poke r x
  return (x + 1)

main :: IO ()
main = do
  r <- newIORef 0
  n <- run r 41
  print n
