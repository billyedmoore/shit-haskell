module Main where
import Control.Exception (ErrorCall(..), SomeException)
import Control.Monad.Catch

safeDiv :: MonadThrow m => Int -> Int -> m Int
safeDiv _ 0 = throwM (ErrorCall "div0")
safeDiv a b = pure (a `div` b)

main :: IO ()
main = do
  let m1 = safeDiv 10 2 :: Maybe Int
      m2 = safeDiv 10 0 :: Maybe Int
      e1 = safeDiv 10 0 :: Either SomeException Int
  print (m1, m2, either (const "caught-either") show e1)
  r <- safeDiv 10 0 `catch` (\(_ :: ErrorCall) -> pure (-1))
  print r
