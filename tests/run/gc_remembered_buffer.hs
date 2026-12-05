import Control.Exception (evaluate)
import Control.Monad (replicateM, zipWithM_)
import Data.IORef
import Data.List (foldl')
import System.Mem (performGC)

churn :: Int -> IO Int
churn n = evaluate (foldl' (\acc i -> acc + length (show (i * i))) 0 [1 .. n])
{-# NOINLINE churn #-}

main :: IO ()
main = do
  refs <- replicateM 5000 (newIORef ([] :: [Int]))
  performGC
  let indices = [1 .. length refs]
  -- More distinct old objects than the initial remembered buffer can hold.
  zipWithM_ (\ref i -> writeIORef ref [i, -i]) refs indices
  -- Write in a second pass so duplicates reach the remembered set.
  zipWithM_ (\ref i -> writeIORef ref [i, 2 * i]) refs indices
  print =<< churn 100000
  let check = do
        values <- mapM readIORef refs
        print (values == map (\i -> [i, 2 * i]) indices)
  check
  performGC
  check
