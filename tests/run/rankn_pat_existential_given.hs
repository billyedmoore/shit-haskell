{-# LANGUAGE RankNTypes #-}
-- A constructor pattern on a constrained rank-N argument (`Flight f` at
-- `forall b. Monoid b => Flight b r`) whose dictionary only an earlier
-- pattern's existential given provides (the shape of tls's runPacketFlight).
import Data.IORef

data Ctx = forall a. (Monoid a, Show a) => Ctx { layer :: [a] -> a, seed :: a }

newtype Flight b r = Flight (IORef b -> IO r)

push :: Monoid b => b -> Flight b ()
push x = Flight (\ref -> modifyIORef ref (<> x))

pushThen :: Monoid b => b -> r -> Flight b r
pushThen x r = Flight (\ref -> modifyIORef ref (<> x) >> pure r)

run :: Ctx -> (forall b. Monoid b => Flight b r) -> IO r
run Ctx{layer = l, seed = s} (Flight f) = do
  ref <- newIORef s
  r <- f ref
  v <- readIORef ref
  print (l [v, s, v])
  pure r

-- The same in a lambda, a case alternative and a pattern guard.
runLam :: Ctx -> (forall b. Monoid b => Flight b r) -> IO r
runLam = \(Ctx _ s) (Flight f) -> do
  ref <- newIORef s
  r <- f ref
  readIORef ref >>= print
  pure r

data Job r = Job Ctx (forall b. Monoid b => Flight b r)

runCase :: Job r -> IO r
runCase j = case j of
  Job (Ctx _ s) (Flight f) -> do
    ref <- newIORef (s <> s)
    r <- f ref
    readIORef ref >>= print
    pure r

runGuard :: Job r -> IO r
runGuard (Job c k)
  | Ctx _ s <- c, Flight f <- k = do
      ref <- newIORef s
      r <- f ref
      readIORef ref >>= print
      pure r

runGuard1 :: Job r -> IO r
runGuard1 j
  | Job (Ctx _ s) (Flight f) <- j = do
      ref <- newIORef s
      r <- f ref
      readIORef ref >>= print
      pure r

-- A record pattern whose field pattern needs the constructor's own dictionaries.
data T = forall a. (Eq a, Num a, Show a) => T { v :: a, w :: a }

isZero :: T -> String
isZero T{v = 0, w = x} = "zero " ++ show x
isZero T{w = x} = "nonzero " ++ show x

main :: IO ()
main = do
  n <- run (Ctx concat "ab") (Flight (\_ -> pure (3 :: Int)))
  print n
  run (Ctx mconcat [1 :: Int, 2]) (push mempty)
  m <- runLam (Ctx concat "xy") (pushThen mempty 'z')
  print m
  runCase (Job (Ctx concat "pq") (push mempty))
  runGuard (Job (Ctx mconcat [7 :: Int]) (push mempty))
  runGuard1 (Job (Ctx concat "g1") (push mempty))
  putStrLn (isZero (T (0 :: Int) 5))
  putStrLn (isZero (T (1.5 :: Double) 2))
