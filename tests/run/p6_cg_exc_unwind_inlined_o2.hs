{-# LANGUAGE MagicHash #-}
module Main where
import Control.Exception (SomeException, bracket, catch, evaluate, throwIO, try)
import Data.IORef
import GHC.Exts

{-# INLINE inner #-}
inner :: Int# -> Int -> IO Int
inner n# k
  | k <= 0 = throwIO (userError ("stop-" ++ show (I# n#)))
  | otherwise = do
      r <- inner (n# +# 1#) (k - 1)
      pure (r + I# n#)

main :: IO ()
main = do
  logRef <- newIORef ([] :: [String])
  let push s = modifyIORef' logRef (++ [s])
  r <- try $
    bracket (push "acq1") (\_ -> push "rel1") $ \_ ->
      bracket (push "acq2") (\_ -> push "rel2") $ \_ ->
        inner 10# 5
  case r :: Either SomeException Int of
    Left e  -> push ("caught:" ++ take 16 (show e))
    Right v -> push ("ok:" ++ show v)
  print =<< readIORef logRef
