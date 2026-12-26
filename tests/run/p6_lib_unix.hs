module Main where
import qualified Data.ByteString.Char8 as BC
import System.Posix.Env (getEnv, setEnv, unsetEnv)
import System.Posix.Files (fileExist, fileSize, getFileStatus, removeLink)
import System.Posix.IO (OpenFileFlags(..), OpenMode(..), closeFd, defaultFileFlags, fdRead, fdWrite, openFd)
import System.Posix.Process (getProcessID)

main :: IO ()
main = do
  pid <- getProcessID
  print (pid > 0)
  setEnv "P6_UNIX_ENV" "val42" True
  v1 <- getEnv "P6_UNIX_ENV"
  unsetEnv "P6_UNIX_ENV"
  v2 <- getEnv "P6_UNIX_ENV"
  print (v1, v2)
  let path = "p6_unix_test.tmp"
  fd <- openFd path ReadWrite (defaultFileFlags { creat = Just 0o600, trunc = True })
  n <- fdWrite fd "unix-ok"
  closeFd fd
  st <- getFileStatus path
  ex1 <- fileExist path
  removeLink path
  ex2 <- fileExist path
  print (n, fileSize st, ex1, ex2, BC.length (BC.pack "unix-ok"))
