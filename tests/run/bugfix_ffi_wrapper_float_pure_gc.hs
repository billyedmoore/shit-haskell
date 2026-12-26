{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign
import Foreign.C.Types
import System.Mem (performGC)

type DblFn = CDouble -> CDouble -> IO CDouble
foreign import ccall "wrapper" mkDbl :: DblFn -> IO (FunPtr DblFn)
foreign import ccall "dynamic" callDbl :: FunPtr DblFn -> DblFn

type FltFn = CFloat -> CFloat -> CFloat
foreign import ccall "wrapper" mkFlt :: FltFn -> IO (FunPtr FltFn)
foreign import ccall "dynamic" callFlt :: FunPtr FltFn -> FltFn

type ManyArgs = CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO CInt
foreign import ccall "wrapper" mkMany :: ManyArgs -> IO (FunPtr ManyArgs)
foreign import ccall "dynamic" callMany :: FunPtr ManyArgs -> ManyArgs

main :: IO ()
main = do
  dfb <- mkDbl (\x y -> pure (x * 2.5 + y))
  print =<< callDbl dfb 4.0 1.25
  freeHaskellFunPtr dfb

  ffb <- mkFlt (\x y -> x + y * 3.0)
  print (callFlt ffb 1.5 2.0)
  freeHaskellFunPtr ffb

  let captured = [1..50 :: Int]
  fp <- mkMany $ \a b c d e f g h -> do
    performGC
    let s = sum (map (+ fromIntegral (a + h)) captured)
    pure (fromIntegral (s + fromIntegral (b + c + d + e + f + g)))
  performGC
  r1 <- callMany fp 1 2 3 4 5 6 7 8
  performGC
  r2 <- callMany fp 2 3 4 5 6 7 8 9
  print (r1, r2)
  freeHaskellFunPtr fp

  let go 0 acc = pure acc
      go n acc = do
        p <- mkDbl (\x y -> pure (x + y + fromIntegral n))
        v <- callDbl p 1.0 2.0
        freeHaskellFunPtr p
        go (n - 1) (acc + v)
  print =<< go (16 :: Int) 0
