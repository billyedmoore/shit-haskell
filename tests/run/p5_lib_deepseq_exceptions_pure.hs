{-# LANGUAGE DeriveGeneric, ScopedTypeVariables #-}
module Main (main) where

import Control.DeepSeq (NFData(..), force, ($!!), deepseq)
import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad.Catch (Exception, ExitCase(..), MonadCatch(..), MonadMask(..), MonadThrow(..), bracket, finally)
import Control.Monad.Catch.Pure (CatchT, runCatch, runCatchT)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (State, execState, modify, runState)
import GHC.Generics (Generic)

data Record = Record Int String [Int] deriving (Eq, Show, Generic)
instance NFData Record

data MyErr = MyErr String deriving (Eq, Show)
instance Exception MyErr

main :: IO ()
main = do
  -- DeepSeq forces nested thunks & catches bottom inside fields
  let good = Record 1 "ok" [1, 2, 3]
      bad  = Record 1 "ok" [1, error "nested-boom", 3]
  print (good `deepseq` force good)
  rBad <- try @ErrorCall (evaluate (id $!! bad))
  print (either (const "caught-deep-bottom") (const "missed") rBad)

  -- Control.Monad.Catch.Pure: runCatch + CatchT over State with generalBracket / bracket / finally
  let pureRes = runCatch $
        catch (throwM (MyErr "oops") >> pure (0 :: Int))
              (\(MyErr s) -> pure (length s))
  print pureRes

  let stateful :: CatchT (State [String]) Int
      stateful =
        bracket
          (lift (modify (++ ["acq"])) >> pure "res")
          (\r -> lift (modify (++ ["rel:" ++ r])))
          (\_ -> finally (lift (modify (++ ["body"])) >> throwM (MyErr "fail"))
                         (lift (modify (++ ["fin"]))))
      (res1, log1) = runState (runCatchT stateful) []
  print (either show show res1, log1)

  -- generalBracket distinguishes ExitCaseSuccess vs ExitCaseException
  let gb :: Bool -> (Either String Int, [String])
      gb shouldFail =
        let (r, st) = runState (runCatchT $
              generalBracket
                (lift (modify (++ ["gb-acq"])) >> pure (10 :: Int))
                (\_ ec -> lift $ modify (++ [case ec of
                    ExitCaseSuccess x   -> "ok:" ++ show x
                    ExitCaseException _ -> "ex"
                    ExitCaseAbort       -> "abort"]))
                (\n -> if shouldFail then throwM (MyErr "gb") else pure (n + 5))) []
        in (either (Left . show) (Right . fst) r, st)
  print (gb False)
  print (gb True)
