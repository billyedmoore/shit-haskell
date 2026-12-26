module Main where
import Foreign.C.Error
import Foreign.C.String
import System.IO.Error (isDoesNotExistError)

main :: IO ()
main = do
  s1 <- withCString "hello-c" peekCString
  s2 <- withCStringLen "abc\0def" peekCStringLen
  s3 <- withCAString "ascii-ok" peekCAString
  print (s1, s2, s3)
  resetErrno
  e0 <- getErrno
  print (e0 == eOK, eNOENT /= eOK)
  let ioe = errnoToIOError "test-loc" eNOENT Nothing (Just "/no/such/file")
  print (isDoesNotExistError ioe)
