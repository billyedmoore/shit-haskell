{-# LANGUAGE CPP #-}
-- The C preprocessor's `__DATE__` and `__TIME__` (koka's `buildDate = __DATE__`).
main :: IO ()
main = do
  print (length __DATE__, length __TIME__)
  print (words __DATE__ !! 0 `elem` words "Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec")
  print [c | c <- __TIME__, c == ':']
