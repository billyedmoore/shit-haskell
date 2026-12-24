{-# LANGUAGE MagicHash, UnboxedTuples #-}
import Data.IORef
import GHC.Exts
import GHC.IO (IO(..))

{-# NOINLINE myId #-}
myId :: a -> a
myId x = x

{-# NOINLINE runWithToken #-}
runWithToken :: (State# RealWorld -> (# State# RealWorld, Maybe Int #)) -> Int -> IO [Int]
runWithToken act n0 = IO (\s0 ->
  let go 0 s = (# s, [] #)
      go n s =
        case myId act s0 of
          (# s1, Just v #) ->
            case go (n - 1) s1 of
              (# s2, vs #) -> (# s2, v : vs #)
          (# s1, Nothing #) -> (# s1, [] #)
  in go n0 s0)

{-# NOINLINE stepIO #-}
stepIO :: IORef Int -> State# RealWorld -> (# State# RealWorld, Maybe Int #)
stepIO ref s = case unIO (do v <- readIORef ref; writeIORef ref (v + 1); pure (Just v)) s of
  r -> r
  where unIO (IO f) = f

main :: IO ()
main = do
  print (myId (42 :: Int))
  ref <- newIORef (0 :: Int)
  print =<< runWithToken (stepIO ref) 5
