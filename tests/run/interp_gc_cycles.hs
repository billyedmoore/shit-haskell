-- Exercises interpreter cycle collection across recursive local closures,
-- mutually recursive closures, cyclic data knots, cyclic IORefs/MVars,
-- streaming lazy lists, and explicit System.Mem.performGC.
import Control.Concurrent (newMVar, putMVar, takeMVar, MVar)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.Mem (performGC)

data RefNode = RefNode Int (IORef RefNode)
data MVarNode = MVarNode Int (MVar MVarNode)

knotSum :: Int -> Int
knotSum n =
  let xs = n : xs
      go 0 _ acc = acc
      go k (y : ys) acc = acc `seq` go (k - 1) ys (acc + y)
      go _ [] acc = acc
   in go 8 xs 0

mutualParity :: Int -> Int
mutualParity n =
  let even' 0 = 1
      even' k = odd' (k - 1)
      odd' 0 = 0
      odd' k = even' (k - 1)
   in even' n

runCycles :: Int -> Int -> IO Int
runCycles 0 acc = return acc
runCycles k acc = do
  r <- newIORef (error "uninit")
  writeIORef r (RefNode k r)
  RefNode v _ <- readIORef r
  m <- newMVar (error "uninit")
  _ <- takeMVar m
  putMVar m (MVarNode v m)
  MVarNode v2 _ <- takeMVar m
  putMVar m (MVarNode v2 m)
  let s = knotSum (v2 `mod` 7) + mutualParity (k `mod` 15)
  if k `mod` 200 == 0 then performGC else return ()
  let acc' = acc + s
  acc' `seq` runCycles (k - 1) acc'

main :: IO ()
main = do
  total <- runCycles 1000 0
  performGC
  print total
  print (length (show [1 .. 5000 :: Integer]))
