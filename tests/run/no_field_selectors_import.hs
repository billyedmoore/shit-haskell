{-# LANGUAGE NoFieldSelectors, DuplicateRecordFields, OverloadedRecordDot #-}
-- Fields imported from a NoFieldSelectors module are not selector functions here: a local
-- `props` does not clash with them (yamlet's Render module).
import NFSRecord

props :: Node -> String
props n = unwords n.props

after :: Int -> Int
after = (+ 1)

main :: IO ()
main = do
  putStrLn (props mkNode)
  print (after mkNode.after)
  let Node { props = ps } = mkNode
  print ps
