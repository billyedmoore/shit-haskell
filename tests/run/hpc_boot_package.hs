-- hpc is one of GHC's boot packages (ghc-lib-parser depends on it).
import Trace.Hpc.Mix (BoxLabel (..), CondBox (..), MixEntry)
import Trace.Hpc.Tix (Tix (..), TixModule (..), tixModuleName, tixModuleTixs)
import Trace.Hpc.Util (HpcPos, fromHpcPos, insideHpcPos, toHash, toHpcPos)

main :: IO ()
main = do
  let outer = toHpcPos (1, 1, 10, 80)
      inner = toHpcPos (2, 4, 3, 7)
  print (fromHpcPos inner, inner)
  print (insideHpcPos inner outer, insideHpcPos outer inner)
  print (read "3:5-3:9" :: HpcPos)
  print (toHash "Main", toHash (1 :: Int, "x"))
  let entry = (inner, BinBox GuardBinBox True) :: MixEntry
  print entry
  let tix = Tix [TixModule "Main" (toHash "Main") 3 [1, 0, 2]]
  print tix
  case tix of
    Tix [m] -> print (tixModuleName m, sum (tixModuleTixs m))
    _ -> pure ()
  print (read (show tix) == tix)
