import QualSubReexport

main :: IO ()
main = mapM_ (print . area) [Circle 1, Square 2]
