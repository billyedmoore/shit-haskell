module Main where
import Control.Monad.Catch
import Control.Monad.Trans.State.Strict

main :: IO ()
main = do
  let res :: Either SomeException (Int, [String])
      res = flip runStateT ["init"] $
        bracket
          (modify (++ ["acq"]) >> pure (10 :: Int))
          (\_ -> modify (++ ["rel"]))
          (\x -> modify (++ ["use"]) >> pure (x + 5))
  print (either (const "ERR") show res)
  let r2 :: Either SomeException (Int, Int)
      r2 = flip runStateT (0 :: Int) $
        catch (modify (+ 1) >> throwM (userError "boom"))
              (\(_ :: SomeException) -> pure 99)
  print (either (const "ERR") show r2)
