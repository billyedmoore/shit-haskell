{-# LANGUAGE RankNTypes, ScopedTypeVariables, TypeApplications, KindSignatures #-}
-- Visible type application on a lambda-bound variable of rank-N type
-- (hyperloglog's `k @s`, megaparsec's `decimal @Integer`).
import Data.Kind (Type)
import Data.Proxy

withNum :: (forall a. Num a => String -> a) -> (Int, Double)
withNum f = (f @Int "x", f @Double "y")

newtype Tagged (s :: Type) = Tagged Int

runTagged :: (forall (s :: Type). Tagged s -> IO r) -> IO r
runTagged k = reify $ \(_ :: Proxy s) -> k @s (Tagged 3)
  where
    reify :: (forall (t :: Type). Proxy t -> r) -> r
    reify g = g (Proxy :: Proxy ())

twoVars :: (forall a b. (Show a, Show b) => a -> b -> String) -> String
twoVars g = g @Int @Bool 1 True ++ g @Char 'c' "s"

main :: IO ()
main = do
  print (withNum (\s -> fromIntegral (length s)))
  r <- runTagged (\(Tagged n) -> pure (n * 2))
  print r
  putStrLn (twoVars (\a b -> show a ++ show b))
