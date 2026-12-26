module Main where
import qualified Control.Monad.Trans.RWS.CPS as RCPS
import qualified Control.Monad.Trans.RWS.Lazy as RL
import qualified Control.Monad.Trans.RWS.Strict as RS

main :: IO ()
main = do
  let rStrict = RS.runRWS (do r <- RS.ask; s <- RS.get; RS.tell [r + s]; RS.put (s * 2); pure (r, s)) (10 :: Int) (3 :: Int)
      rLazy   = RL.runRWS (do r <- RL.ask; s <- RL.get; RL.tell [r + s]; RL.put (s * 2); pure (r, s)) (10 :: Int) (3 :: Int)
      rCPS    = RCPS.runRWS (do r <- RCPS.ask; s <- RCPS.get; RCPS.tell [r + s]; RCPS.put (s * 2); pure (r, s)) (10 :: Int) (3 :: Int)
  print (rStrict, rLazy, rCPS)
  print (rStrict == rLazy, rLazy == rCPS)
