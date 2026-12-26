module Main where
import System.Console.GetOpt

data Flag = Verbose | Output String | Level (Maybe String) deriving (Show, Eq)

opts :: [OptDescr Flag]
opts =
  [ Option ['v'] ["verbose"] (NoArg Verbose) "verbose output"
  , Option ['o'] ["output"]  (ReqArg Output "FILE") "output file"
  , Option ['l'] ["level"]   (OptArg Level "LVL") "log level"
  ]

main :: IO ()
main = do
  print (getOpt Permute opts ["-v", "in1", "-o", "out.txt", "--level=3", "in2"])
  print (getOpt RequireOrder opts ["-v", "in1", "-o", "out.txt"])
  print (getOpt Permute opts ["--unknown"])
  print (not (null (usageInfo "Usage:" opts)))
