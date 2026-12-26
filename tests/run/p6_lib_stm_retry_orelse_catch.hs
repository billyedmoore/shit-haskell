module Main where
import Control.Concurrent.STM
import Control.Exception (ErrorCall(..))

main :: IO ()
main = do
  tv <- newTVarIO (0 :: Int)
  -- orElse rolls back the left branch on retry:
  res1 <- atomically $
    (do writeTVar tv 999; check False; pure "left")
    `orElse`
    (do v <- readTVar tv; pure ("right:" ++ show v))
  -- catchSTM rolls back inner mutation on throwSTM:
  res2 <- atomically $
    catchSTM
      (do writeTVar tv 777; throwSTM (ErrorCall "boom"))
      (\(ErrorCall m) -> do v <- readTVar tv; pure ("caught:" ++ m ++ ":" ++ show v))
  final <- readTVarIO tv
  print (res1, res2, final)
