module Main (main) where

import qualified System.FilePath.Posix as FP
import qualified System.FilePath.Windows as FW
import qualified System.OsString as OS
import qualified System.OsString.Posix as OSP
import qualified System.OsString.Windows as OSW
import qualified System.OsPath as OP
import qualified System.OsPath.Posix as OPP
import qualified System.OsPath.Windows as OPW

main :: IO ()
main = do
  -- FilePath.Posix & FilePath.Windows
  print (FP.normalise "/a/./b//c.tar.gz", FP.splitExtensions "foo.tar.gz", FP.makeRelative "/usr/local" "/usr/local/bin/ghc")
  print (FW.splitDrive "C:\\Users\\alice\\doc.txt")
  print (FW.splitDrive "\\\\server\\share\\file.bin")
  print (FW.normalise "C:\\a\\./b\\\\c.txt", FW.takeExtension "archive.tar.gz", FW.replaceExtension "foo.hs" ".o")
  print (FW.combine "C:\\dir" "sub\\file.txt")

  -- OsString / OsString.Posix / OsString.Windows
  os1 <- OS.encodeUtf "hello-os-string"
  dec1 <- OS.decodeUtf os1
  print (dec1, OS.pack (OS.unpack os1) == os1)

  let Just ps = OSP.encodeUtf "/tmp/foo/bar.txt"
      Just ws = OSW.encodeUtf "C:\\Users\\bob\\notes.md"
  print (OSP.decodeUtf ps :: Maybe String, OSW.decodeUtf ws :: Maybe String)

  -- OsPath / OsPath.Posix / OsPath.Windows
  opDir <- OP.encodeUtf "alpha"
  opFile <- OP.encodeUtf "beta.tar.gz"
  let joined = opDir OP.</> opFile
  jStr <- OP.decodeUtf joined
  let (dPart, fPart) = OP.splitFileName joined
  dStr <- OP.decodeUtf dPart
  fStr <- OP.decodeUtf fPart
  print (jStr, dStr, fStr)

  let Just pp1 = OPP.encodeUtf "/var/log"
      Just pp2 = OPP.encodeUtf "app.log.1"
      ppJoined = pp1 OPP.</> pp2
  print (OPP.decodeUtf ppJoined :: Maybe String, OPP.decodeUtf (OPP.dropExtensions ppJoined) :: Maybe String)

  let Just wp1 = OPW.encodeUtf "D:\\work"
      Just wp2 = OPW.encodeUtf "proj\\main.hs"
      wpJoined = wp1 OPW.</> wp2
  print (OPW.decodeUtf wpJoined :: Maybe String, OPW.decodeUtf (OPW.takeExtension wpJoined) :: Maybe String)
