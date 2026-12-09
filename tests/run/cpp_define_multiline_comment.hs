{-# LANGUAGE CPP #-}
-- A #define whose C comment runs over the next lines (ghc-events' EventLogFormat.h).
#define EVENT_HEAP_LIVE           51 /* (heap_capset, live_bytes) */
#define EVENT_HEAP_INFO_GHC       52 /* (heap_capset, n_generations,
                                         max_heap_size, alloc_area_size,
                                         mblock_size, block_size) */
#define EVENT_GC_STATS_GHC        53 /* (heap_capset, generation,
                                         par_max_copied, par_tot_copied) */

main :: IO ()
main = do
  print (EVENT_HEAP_LIVE :: Int, EVENT_HEAP_INFO_GHC :: Int, EVENT_GC_STATS_GHC :: Int)
  print __LINE__
  putStrLn glob
#define GLOB "src/*.hs"
#if 1
glob :: String
glob = GLOB
#endif
