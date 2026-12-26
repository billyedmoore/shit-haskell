module Main where

import Control.Monad.Catch
import Control.Monad.Trans.State.Strict (StateT, runStateT, modify')

data Boom = Boom Int deriving (Eq, Show)
instance Exception Boom

polyThrow :: MonadThrow m => Int -> m Int
polyThrow n = if n < 0 then throwM (Boom n) else pure (n * 2)

main :: IO ()
main = do
  let rMaybe1 = polyThrow 5 :: Maybe Int
      rMaybe2 = polyThrow (-1) :: Maybe Int
      rEither = case (polyThrow (-2) :: Either SomeException Int) of
                  Left e  -> show (fromException e :: Maybe Boom)
                  Right _ -> "ok"
  (rIO, st) <- flip runStateT (0 :: Int) $
    catch
      (bracket_ (modify' (+ 1)) (modify' (+ 10)) (modify' (+ 100) >> throwM (Boom 7)))
      (\(Boom k) -> pure (k + 1000))
  print (rMaybe1, rMaybe2, rEither, rIO, st)
