module Main where
import Control.Applicative
import Control.Monad.Trans.Class
import Control.Monad.Trans.Identity
import Control.Monad.Trans.Maybe

main :: IO ()
main = do
  let r1 = runIdentityT (IdentityT (Just (20 :: Int)) >>= \x -> lift (Just (x + 22)))
  print r1
  let m1 = runMaybeT $ do
        a <- MaybeT (pure (Just (10 :: Int)))
        b <- empty <|> MaybeT (pure (Just 32))
        pure (a + b)
  print (m1 :: [Maybe Int])
  let m2 = runMaybeT $ do
        _ <- MaybeT (Right Nothing :: Either String (Maybe Int))
        pure (99 :: Int)
  print m2
