module Main where
import Text.Printf

main :: IO ()
main = do
  putStrLn (printf "%d %05d %-6s %x %X %o %%" (42 :: Int) (7 :: Int) "hi" (255 :: Int) (255 :: Int) (64 :: Int))
  putStrLn (printf "%.3f %.2e %c" (3.14159 :: Double) (1234.5 :: Double) 'Q')
  printf "direct:%d:%s\n" (99 :: Int) "ok"
