module QDoMod ((>>=), (>>), return) where
import Prelude (Int, (++), (+), ($))
import qualified Prelude as P

(>>=) :: (Int, [P.String]) -> (Int -> (Int, [P.String])) -> (Int, [P.String])
(x, logs) >>= f = let (y, logs2) = f x in (y, logs ++ logs2)

(>>) :: (Int, [P.String]) -> (Int, [P.String]) -> (Int, [P.String])
(x, l1) >> (y, l2) = (x + y, l1 ++ l2)

return :: Int -> (Int, [P.String])
return x = (x, ["ret"])
