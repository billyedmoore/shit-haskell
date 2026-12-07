{-# LANGUAGE ForeignFunctionInterface #-}
import Data.Coerce (coerce)
import Foreign.C.String (peekCAString)
import Foreign.C.Types (CChar, CInt(..))
import Foreign.Ptr (Ptr)
import Foreign.C.ConstPtr (ConstPtr(..))

newtype WrappedPtr a = WrappedPtr (Ptr a)
newtype Tagged s a = Tagged a

foreign import ccall unsafe "string.h strerror"
  c_strerror_const :: CInt -> IO (ConstPtr CChar)

foreign import ccall unsafe "string.h strerror"
  c_strerror_wrapped :: CInt -> IO (WrappedPtr CChar)

foreign import ccall unsafe "stdlib.h abs"
  c_abs_tagged :: CInt -> Tagged Int CInt

main :: IO ()
main = do
  ConstPtr p1 <- c_strerror_const 0
  s1 <- peekCAString p1
  s2 <- (coerce peekCAString :: WrappedPtr CChar -> IO String) =<< c_strerror_wrapped 0
  print (not (null s1), s1 == s2)
  let Tagged (CInt r) = c_abs_tagged (-42)
  print r
