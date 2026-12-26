module Main (main) where

import Control.Applicative.Backwards (Backwards(..))
import Control.Applicative.Lift (Lift(..), unLift, mapLift, elimLift)
import Control.Monad.Trans.Accum (runAccum, add, look)
import Control.Monad.Trans.Cont (runCont, callCC)
import Control.Monad.Trans.Identity (IdentityT(..))
import qualified Control.Monad.Trans.RWS.CPS as RWSC
import Control.Monad.Trans.Select (runSelect, select)
import qualified Control.Monad.Trans.Writer.CPS as WCPS
import qualified Control.Monad.Trans.Writer.Lazy as WL
import Data.Functor.Constant (Constant(..))
import Data.Functor.Reverse (Reverse(..))
import Data.Monoid (Sum(..))

main :: IO ()
main = do
  -- Backwards reverses effect order in Applicative
  let bw = forwards ((,) <$> Backwards (WL.writer (1 :: Int, ["a"])) <*> Backwards (WL.writer (2 :: Int, ["b"])))
  print (WL.runWriter bw)

  -- Lift, Constant, Reverse
  let l1 = Pure (10 :: Int) :: Lift Maybe Int
      l2 = Other (Just 20)
  print (unLift ((+) <$> l1 <*> l2))
  print (elimLift (* 2) (maybe 0 (+ 1)) l1, elimLift (* 2) (maybe 0 (+ 1)) (mapLift (fmap (+ 5)) l2))
  print (getConstant (Constant (Sum (3 :: Int)) *> Constant (Sum 4)))
  print (foldr (:) [] (Reverse ([1, 2, 3, 4] :: [Int])))

  -- IdentityT
  print (runIdentityT (IdentityT (Just (5 :: Int)) >>= \x -> IdentityT (Just (x * 3))))

  -- Writer.CPS & RWS.CPS
  let wRes = WCPS.runWriter $ do
        WCPS.tell ["start"]
        (v, logged) <- WCPS.listen (WCPS.tell ["mid"] >> pure (42 :: Int))
        WCPS.censor (map ("!" ++)) (WCPS.tell ["end"])
        pure (v, logged)
  print wRes

  let rwsRes = RWSC.runRWS (do
        r <- RWSC.ask
        s <- RWSC.get
        RWSC.put (s + r)
        RWSC.tell [r, s]
        RWSC.local (* 10) RWSC.ask
        ) (3 :: Int) (10 :: Int)
  print rwsRes

  -- Accum, Select, Cont callCC
  print (runAccum (add (Sum (5 :: Int)) >> look >>= \x -> add (Sum 2) >> pure x) (Sum 1))
  let sel = select (\k -> head [x | x <- [1..10 :: Int], k x])
  print (runSelect sel (\x -> x * x > 50))
  let contVal = runCont (callCC $ \exit -> do
        a <- pure (10 :: Int)
        _ <- exit (a + 5)
        pure (999 :: Int)
        ) id
  print contVal
