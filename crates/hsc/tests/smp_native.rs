//! Integration tests for native SMP multi-core RTS (`-threaded`, `+RTS -N[k]`,
//! `-with-rtsopts=-N[k]`, `HSC_CAPABILITIES`, `setNumCapabilities`, `forkOn`,
//! `threadCapability`, `rtsSupportsBoundThreads`/`rts_isThreaded`, `System.Timeout`,
//! STM opacity/isolation, GC roots/dead_stacks stress, blackhole deadlock detection,
//! safe FFI under GC, `forkProcess` under SMP, and `hsc --info`).

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

/// The compiler, with its runtime beside it (`cargo test` alone does not put it there).
fn hsc() -> &'static Path {
    &hsc_testkit::toolchain().hsc
}

struct TempDir(PathBuf);

impl TempDir {
    fn new(label: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let n = NEXT.fetch_add(1, Ordering::Relaxed);
        let dir = std::env::temp_dir().join(format!("hsc-smp-{label}-{}-{n}", std::process::id()));
        let _ = fs::remove_dir_all(&dir);
        fs::create_dir_all(&dir).expect("create temp dir");
        TempDir(dir)
    }

    fn path(&self) -> &Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}

fn repo_root() -> PathBuf {
    fs::canonicalize(Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")).expect("repo root")
}

fn compile_hs(src: &Path, extra: &[&str], out_path: &Path) {
    let st = Command::new(hsc())
        .current_dir(repo_root())
        .args(["--native", "-O1"])
        .args(extra)
        .arg(src)
        .arg("-o")
        .arg(out_path)
        .output()
        .expect("compile hs");
    assert!(
        st.status.success(),
        "hsc compile {:?} failed:\nstdout: {}\nstderr: {}",
        extra,
        String::from_utf8_lossy(&st.stdout),
        String::from_utf8_lossy(&st.stderr)
    );
}

#[test]
fn info_reports_smp_and_threaded_way() {
    let out = Command::new(hsc()).arg("--info").output().expect("run hsc --info");
    assert!(out.status.success(), "hsc --info failed");
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(
        stdout.contains("(\"Support SMP\",\"YES\")"),
        "expected Support SMP YES in --info:\n{stdout}"
    );
    assert!(
        stdout.contains("(\"RTS ways\",\"v thr\")"),
        "expected RTS ways v thr in --info:\n{stdout}"
    );
}

#[test]
fn smp_native_caps_rtsopts_env_set_caps_and_safe_ffi() {
    let tmp = TempDir::new("caps");
    let src = tmp.path().join("SmpTest.hs");
    let exe_threaded = tmp.path().join("smp_threaded");
    let exe_rtsopts = tmp.path().join("smp_rtsopts");
    let exe_unthreaded = tmp.path().join("smp_unthreaded");

    fs::write(
        &src,
        r#"{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Control.Concurrent
import Control.Monad
import Foreign.C.Types
import System.Environment (getArgs)
import System.Mem (performGC)

foreign import ccall safe "usleep" c_usleep :: CUInt -> IO CInt
foreign import ccall unsafe "rts_isThreaded" c_rts_is_threaded :: IO CInt

main :: IO ()
main = do
  args <- getArgs
  c0 <- getNumCapabilities
  thr <- c_rts_is_threaded
  putStrLn ("init=" ++ show c0 ++ " bound=" ++ show rtsSupportsBoundThreads ++ " thr=" ++ show thr ++ " args=" ++ show args)
  when (c0 >= 2) $ do
    mvs <- replicateM c0 newEmptyMVar
    forM_ (zip [0..c0-1] mvs) $ \(c, mv) -> forkOn c $ do
      tid <- myThreadId
      (actual, _) <- threadCapability tid
      putMVar mv (c, actual)
    rs <- mapM takeMVar mvs
    when (any (\(w, g) -> w /= g) rs) $ error ("forkOn mismatch: " ++ show rs)
    -- Safe FFI calls exceeding cap count while forcing GCs
    ffis <- replicateM (c0 * 2) newEmptyMVar
    forM_ ffis $ \mv -> forkIO (c_usleep 10000 >> putMVar mv (1 :: Int))
    replicateM_ 3 performGC
    res <- mapM takeMVar ffis
    when (sum res /= c0 * 2) $ error "safe ffi mismatch"
  when ("upgrade" `elem` args) $ do
    setNumCapabilities 4
    c1 <- getNumCapabilities
    putStrLn ("upgraded=" ++ show c1)
    mvs <- replicateM 4 newEmptyMVar
    forM_ (zip [0..3] mvs) $ \(c, mv) -> forkOn c $ do
      tid <- myThreadId
      (actual, _) <- threadCapability tid
      putMVar mv (c, actual)
    rs <- mapM takeMVar mvs
    when (any (\(w, g) -> w /= g) rs) $ error ("upgraded forkOn mismatch: " ++ show rs)
  putStrLn "DONE"
"#,
    )
    .expect("write SmpTest.hs");

    compile_hs(&src, &["-threaded"], &exe_threaded);
    compile_hs(&src, &["-threaded", "-with-rtsopts=-N4"], &exe_rtsopts);
    compile_hs(&src, &[], &exe_unthreaded);

    // 1. Default unthreaded binary: 1 cap, rtsSupportsBoundThreads == False, rts_isThreaded == 0.
    let out = Command::new(&exe_unthreaded).output().expect("run unthreaded");
    assert!(out.status.success());
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=1 bound=False thr=0 args=[]"), "unthreaded stdout:\n{s}");

    // 2. Threaded binary with +RTS -N4 -RTS a b: 4 caps, bound=False, thr=1, RTS args stripped.
    let out = Command::new(&exe_threaded)
        .args(["+RTS", "-N4", "-RTS", "a", "b"])
        .output()
        .expect("run +RTS -N4");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=4 bound=False thr=1 args=[\"a\",\"b\"]"), "+RTS -N4 stdout:\n{s}");
    assert!(s.contains("DONE"));

    // 3. Threaded binary with HSC_CAPABILITIES=3.
    let out = Command::new(&exe_threaded)
        .env("HSC_CAPABILITIES", "3")
        .output()
        .expect("run HSC_CAPABILITIES=3");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=3 bound=False thr=1 args=[]"), "HSC_CAPABILITIES=3 stdout:\n{s}");

    // 4. -with-rtsopts=-N4 baked into binary.
    let out = Command::new(&exe_rtsopts).arg("baked").output().expect("run -with-rtsopts=-N4");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=4 bound=False thr=1 args=[\"baked\"]"), "-with-rtsopts stdout:\n{s}");

    // 5. Dynamic setNumCapabilities 4 starting from -N1.
    let out = Command::new(&exe_threaded)
        .args(["+RTS", "-N1", "-RTS", "upgrade"])
        .output()
        .expect("run setNumCapabilities upgrade");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=1 bound=False thr=1 args=[\"upgrade\"]"), "upgrade stdout:\n{s}");
    assert!(s.contains("upgraded=4"), "upgrade stdout:\n{s}");
    assert!(s.contains("DONE"));

    // 6. `--RTS` inside `+RTS` terminates RTS option parsing permanently.
    let out = Command::new(&exe_threaded)
        .args(["+RTS", "-N2", "--RTS", "+RTS", "-N4"])
        .output()
        .expect("run --RTS inside +RTS");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(
        s.contains("init=2 bound=False thr=1 args=[\"+RTS\",\"-N4\"]"),
        "--RTS inside +RTS stdout:\n{s}"
    );

    // 7. Invalid `-N0` and `-Nabc` are rejected cleanly with non-zero exit status.
    for bad in ["-N0", "-Nabc"] {
        let out = Command::new(&exe_threaded)
            .args(["+RTS", bad, "-RTS"])
            .output()
            .expect("run bad -N");
        assert!(
            !out.status.success(),
            "expected failure for {bad}, got success:\nstdout: {}\nstderr: {}",
            String::from_utf8_lossy(&out.stdout),
            String::from_utf8_lossy(&out.stderr)
        );
    }
}

#[test]
fn smp_timeout_and_bound_threads() {
    let tmp = TempDir::new("timeout");
    let src = tmp.path().join("TimeoutTest.hs");
    let exe = tmp.path().join("timeout_test");

    fs::write(
        &src,
        r#"module Main where

import Control.Concurrent
import Control.Exception (SomeException, try)
import System.Timeout (timeout)

main :: IO ()
main = do
  r1 <- timeout 300000 (pure (42 :: Int))
  r2 <- timeout 20000 (threadDelay 500000 >> pure (1 :: Int))
  r3 <- runInUnboundThread (pure (99 :: Int))
  e4 <- try (forkOS (pure ())) :: IO (Either SomeException ThreadId)
  e5 <- try (runInBoundThread (pure (1 :: Int))) :: IO (Either SomeException Int)
  putStrLn
    ( "r1=" ++ show r1
        ++ " r2=" ++ show r2
        ++ " r3=" ++ show r3
        ++ " forkOS_err=" ++ show (either (const True) (const False) e4)
        ++ " bound_err=" ++ show (either (const True) (const False) e5)
    )
"#,
    )
    .expect("write TimeoutTest.hs");

    compile_hs(&src, &["-threaded"], &exe);
    let out = Command::new(&exe)
        .args(["+RTS", "-N4", "-RTS"])
        .output()
        .expect("run TimeoutTest");
    assert!(
        out.status.success(),
        "TimeoutTest failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(
        s.contains("r1=Just 42 r2=Nothing r3=99 forkOS_err=True bound_err=True"),
        "TimeoutTest unexpected stdout:\n{s}"
    );
}

#[test]
fn smp_stm_opacity_isolation_and_dedup() {
    let tmp = TempDir::new("stm");
    let src = tmp.path().join("StmTest.hs");
    let exe = tmp.path().join("stm_test");

    fs::write(
        &src,
        r#"{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (ErrorCall(..), try)
import Control.Monad

main :: IO ()
main = do
  a <- newTVarIO (500 :: Int)
  b <- newTVarIO (500 :: Int)
  doneFlag <- newTVarIO False
  workers <- replicateM 3 newEmptyMVar
  -- 3 writers moving value between a and b, including duplicate intermediate writes to the same TVar
  forM_ (zip [1..3 :: Int] workers) $ \(wid, mv) -> forkIO $ do
    forM_ [1..400 :: Int] $ \i -> atomically $ do
      va <- readTVar a
      vb <- readTVar b
      let delta = if even (i + wid) then 7 else -7
      -- Intermediate bogus write that must NEVER be visible to concurrent readers
      writeTVar a 999999
      writeTVar a (va + delta)
      writeTVar b (vb - delta)
    putMVar mv ()

  -- Reader checking multi-TVar invariant and throwing if torn/zombie snapshot is ever seen
  readerDone <- newEmptyMVar
  _ <- forkIO $ do
    let loop !n = do
          (va, vb, stop) <- atomically $ do
            va <- readTVar a
            vb <- readTVar b
            when (va + vb /= 1000 || va == 999999) $
              error ("INVARIANT BROKEN: " ++ show (va, vb))
            stop <- readTVar doneFlag
            pure (va, vb, stop)
          when (va + vb /= 1000) $ error "POST INVARIANT BROKEN"
          if stop && n >= 200 then putMVar readerDone n else loop (n + 1)
    loop (0 :: Int)

  mapM_ takeMVar workers
  atomically (writeTVar doneFlag True)
  reads <- takeMVar readerDone
  (fa, fb) <- atomically $ (,) <$> readTVar a <*> readTVar b
  -- Also verify real exceptions still propagate when read-set IS valid
  ex <- try (atomically (readTVar a >> throwSTM (ErrorCall "expected"))) :: IO (Either ErrorCall ())
  putStrLn ("sum=" ++ show (fa + fb) ++ " reads_ok=" ++ show (reads >= 200) ++ " ex_ok=" ++ show (either (const True) (const False) ex))
"#,
    )
    .expect("write StmTest.hs");

    compile_hs(&src, &["-threaded"], &exe);
    let out = Command::new(&exe)
        .args(["+RTS", "-N4", "-RTS"])
        .output()
        .expect("run StmTest");
    assert!(
        out.status.success(),
        "StmTest failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(
        s.contains("sum=1000 reads_ok=True ex_ok=True"),
        "StmTest unexpected stdout:\n{s}"
    );
}

#[test]
fn smp_rapid_set_num_capabilities_and_pre_upgrade_state() {
    let tmp = TempDir::new("setcaps");
    let src = tmp.path().join("SetCapsTest.hs");
    let exe = tmp.path().join("setcaps_test");
    let exe_unthr = tmp.path().join("setcaps_unthr");

    fs::write(
        &src,
        r#"{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Concurrent
import Control.Exception (MaskingState(..), getMaskingState, mask_)
import Control.Monad
import System.Environment (getArgs)
import System.Mem (performGC)

main :: IO ()
main = do
  args <- getArgs
  if "multi_blocked" `elem` args then do
    gate <- newEmptyMVar
    _ <- forkIO (takeMVar gate)
    -- Another thread is actively alive: setNumCapabilities must stay at 1.
    setNumCapabilities 4
    c <- getNumCapabilities
    putMVar gate ()
    putStrLn ("after_multi=" ++ show c)
  else if "unthreaded" `elem` args then do
    setNumCapabilities 4
    c <- getNumCapabilities
    putStrLn ("after_unthr=" ++ show c)
  else do
    -- Allocate pre-upgrade MVars before upgrading 1 -> 2 -> 4 -> 8
    pre1 <- newEmptyMVar
    pre2 <- newEmptyMVar
    msAfter <- mask_ $ do
      setNumCapabilities 2
      getMaskingState
    when (msAfter /= MaskedInterruptible) $ error ("mask lost across upgrade: " ++ show msAfter)
    -- Back-to-back growth (stresses CapPtr vs rt.caps Vec reallocation)
    setNumCapabilities 4
    setNumCapabilities 8
    c8 <- getNumCapabilities
    -- Shrink to 1, enqueue work, then scale back up to 4 (verifies parked workers wake)
    setNumCapabilities 1
    setNumCapabilities 4
    c4 <- getNumCapabilities
    -- Allocate post-upgrade MVars and verify zero key collision with pre-upgrade MVars
    post1 <- newEmptyMVar
    post2 <- newEmptyMVar
    _ <- forkOn 1 (putMVar pre1 (10 :: Int))
    _ <- forkOn 2 (putMVar post1 (20 :: Int))
    _ <- forkOn 3 (putMVar pre2 (30 :: Int))
    _ <- forkOn 0 (putMVar post2 (40 :: Int))
    performGC
    vals <- mapM takeMVar [pre1, post1, pre2, post2]
    putStrLn ("c8=" ++ show c8 ++ " c4=" ++ show c4 ++ " vals=" ++ show vals)
"#,
    )
    .expect("write SetCapsTest.hs");

    compile_hs(&src, &["-threaded"], &exe);
    compile_hs(&src, &[], &exe_unthr);

    // Threaded: start at -N1, upgrade 1 -> 2 -> 4 -> 8 -> 1 -> 4 with pre-upgrade MVars + mask.
    let out = Command::new(&exe)
        .args(["+RTS", "-N1", "-RTS"])
        .output()
        .expect("run SetCapsTest");
    assert!(
        out.status.success(),
        "SetCapsTest failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("c8=8 c4=4 vals=[10,20,30,40]"), "SetCapsTest stdout:\n{s}");

    // Threaded -N1 with an actively alive forked thread: setNumCapabilities 4 must stay at 1.
    let out = Command::new(&exe)
        .args(["+RTS", "-N1", "-RTS", "multi_blocked"])
        .output()
        .expect("run SetCapsTest multi_blocked");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("after_multi=1"), "multi_blocked stdout:\n{s}");

    // Unthreaded binary: setNumCapabilities 4 must stay at 1.
    let out = Command::new(&exe_unthr)
        .arg("unthreaded")
        .output()
        .expect("run SetCapsTest unthreaded");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("after_unthr=1"), "unthreaded stdout:\n{s}");
}

#[test]
fn smp_gc_roots_dead_stacks_args_and_ratio_stress() {
    let tmp = TempDir::new("gcstress");
    let src = tmp.path().join("GcStress.hs");
    let exe = tmp.path().join("gc_stress");

    fs::write(
        &src,
        r#"{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Concurrent
import Control.Monad
import Data.IORef
import Data.Ratio
import System.Mem (performGC)

main :: IO ()
main = do
  ref <- newIORef (0 :: Int)
  -- Spawn waves of short-lived threads to stress per-cap dead_stacks, idle-cap Machine::args
  -- clearing, Ratio literal cm.stable rooting, and atomic thunk/IORef reads under tiny nursery.
  forM_ [1..12 :: Int] $ \wave -> do
    mvs <- replicateM 24 newEmptyMVar
    forM_ (zip [1..24 :: Int] mvs) $ \(i, mv) -> forkIO $ do
      let !r1 = (1.5 :: Rational) + fromIntegral i % 4
      let !r2 = (3.25 :: Rational) * fromIntegral wave
      let !xs = sum [1 .. 80 + i]
      atomicModifyIORef' ref (\acc -> (acc + 1, ()))
      when (i `mod` 8 == 0) performGC
      putMVar mv (xs + fromInteger (numerator r1) + fromInteger (numerator r2))
    rs <- mapM takeMVar mvs
    when (length rs /= 24) $ error "short wave"
    performGC
  total <- readIORef ref
  putStrLn ("waves_ok total=" ++ show total)
"#,
    )
    .expect("write GcStress.hs");

    compile_hs(&src, &["-threaded"], &exe);
    let out = Command::new(&exe)
        .env("HSC_NURSERY_WORDS", "16384")
        .args(["+RTS", "-N4", "-RTS"])
        .output()
        .expect("run GcStress");
    assert!(
        out.status.success(),
        "GcStress failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("waves_ok total=288"), "GcStress stdout:\n{s}");
}

#[test]
fn smp_blackhole_parking_and_deadlock_detection() {
    let tmp = TempDir::new("blackhole");
    let src = tmp.path().join("BlackholeTest.hs");
    let exe = tmp.path().join("blackhole_test");

    fs::write(
        &src,
        r#"{-# LANGUAGE BangPatterns #-}
module Main where

import Control.Concurrent
import Control.Exception (BlockedIndefinitelyOnMVar(..), SomeException, evaluate, try)
import Control.Monad
import System.Environment (getArgs)
import System.IO.Unsafe (unsafePerformIO)

fib :: Int -> Int
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["shared"] -> do
      let shared = fib 30
      mvs <- replicateM 4 newEmptyMVar
      forM_ (zip [0..3] mvs) $ \(c, mv) -> forkOn c $ do
        v <- evaluate shared
        putMVar mv v
      rs <- mapM takeMVar mvs
      putStrLn ("shared=" ++ show rs)
    ["cycle"] -> do
      -- Mutual blackhole cycle across two threads: must detect NonTermination (<<loop>>)
      gate <- newEmptyMVar
      let x = unsafePerformIO (takeMVar gate >> evaluate y) :: Int
          y = unsafePerformIO (threadDelay 20000 >> evaluate x) :: Int
      rB <- newEmptyMVar
      _ <- forkOn 1 $ do
        res <- try (evaluate y) :: IO (Either SomeException Int)
        putMVar rB (either (const "exc") show res)
      putMVar gate ()
      resA <- try (evaluate x) :: IO (Either SomeException Int)
      bStr <- takeMVar rB
      putStrLn ("cycleA=" ++ either (const "exc") show resA ++ " cycleB=" ++ bStr)
    ["mvar_bh"] -> do
      -- Thread A evaluates a thunk that blocks on an empty MVar; Thread B forces that thunk.
      -- Deadlock detector must surface BlockedIndefinitelyOnMVar and unwind the blackhole!
      deadMv <- newEmptyMVar :: IO (MVar Int)
      let t = unsafePerformIO (takeMVar deadMv) :: Int
      rB <- newEmptyMVar
      _ <- forkOn 1 $ do
        threadDelay 20000
        res <- try (evaluate t) :: IO (Either SomeException Int)
        putMVar rB (either (const "exc") show res)
      resA <- try (evaluate t) :: IO (Either BlockedIndefinitelyOnMVar Int)
      bStr <- takeMVar rB
      putStrLn ("mvarA=" ++ either (const "blocked_mvar") show resA ++ " mvarB=" ++ bStr)
    _ -> error "unknown mode"
"#,
    )
    .expect("write BlackholeTest.hs");

    compile_hs(&src, &["-threaded"], &exe);

    // 1. Shared slow thunk across 4 caps.
    let out = Command::new(&exe)
        .args(["+RTS", "-N4", "-RTS", "shared"])
        .output()
        .expect("run BlackholeTest shared");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("shared=[832040,832040,832040,832040]"), "shared stdout:\n{s}");

    // 2. Mutual blackhole cycle -> NonTermination instead of infinite hang.
    let out = Command::new(&exe)
        .args(["+RTS", "-N4", "-RTS", "cycle"])
        .output()
        .expect("run BlackholeTest cycle");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("cycleA=exc cycleB=exc"), "cycle stdout:\n{s}");

    // 3. Blackhole waiting on deadlocked MVar -> BlockedIndefinitelyOnMVar + unwind wakes waiter.
    let out = Command::new(&exe)
        .args(["+RTS", "-N4", "-RTS", "mvar_bh"])
        .output()
        .expect("run BlackholeTest mvar_bh");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("mvarA=blocked_mvar mvarB=exc"), "mvar_bh stdout:\n{s}");
}

#[test]
fn smp_fork_process_from_cap0_and_worker_cap() {
    let tmp = TempDir::new("forkproc");
    let src = tmp.path().join("ForkProcTest.hs");
    let exe = tmp.path().join("forkproc_test");

    fs::write(
        &src,
        r#"module Main where

import Control.Concurrent
import Control.Monad
import Foreign.StablePtr
import System.Exit
import System.IO
import System.Mem (performGC)
import System.Posix.Process

childWork :: String -> StablePtr Int -> IO ()
childWork tag sp = do
  -- Verify StablePtr survived transfer from SharedMeta into child Machine
  v <- deRefStablePtr sp
  -- Verify setNumCapabilities cannot re-enable dead SMP in forked child
  setNumCapabilities 4
  caps <- getNumCapabilities
  -- Allocate heavily and trigger GC in the forked child
  let xs = sum [1 .. 50000 :: Int]
  performGC
  d <- newEmptyMVar
  _ <- forkIO (putMVar d (v + caps + xs))
  res <- takeMVar d
  when (caps /= 1 || v /= 777 || res /= 777 + 1 + 1250025000) $
    exitWith (ExitFailure 9)
  putStrLn ("child_" ++ tag ++ "_ok")

main :: IO ()
main = do
  sp <- newStablePtr (777 :: Int)
  -- Keep worker capabilities busy allocating while forkProcess runs
  stop <- newEmptyMVar
  let bg = do
        done <- tryTakeMVar stop
        case done of
          Just () -> putMVar stop ()
          Nothing -> do
            let _ = sum [1 .. 2000 :: Int]
            yield
            bg
  replicateM_ 3 (forkIO bg)
  hFlush stdout

  -- 1. forkProcess from Cap 0
  p0 <- forkProcess (childWork "cap0" sp)
  st0 <- getProcessStatus True False p0

  -- 2. forkProcess from worker Cap 1
  mv1 <- newEmptyMVar
  _ <- forkOn 1 $ do
    p1 <- forkProcess (childWork "cap1" sp)
    st1 <- getProcessStatus True False p1
    putMVar mv1 st1
  st1 <- takeMVar mv1

  putMVar stop ()
  freeStablePtr sp
  putStrLn ("st0=" ++ show st0 ++ " st1=" ++ show st1)
"#,
    )
    .expect("write ForkProcTest.hs");

    compile_hs(&src, &["-threaded"], &exe);
    let out = Command::new(&exe)
        .args(["+RTS", "-N4", "-RTS"])
        .output()
        .expect("run ForkProcTest");
    assert!(
        out.status.success(),
        "ForkProcTest failed:\nstdout: {}\nstderr: {}",
        String::from_utf8_lossy(&out.stdout),
        String::from_utf8_lossy(&out.stderr)
    );
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("child_cap0_ok"), "missing child_cap0_ok:\n{s}");
    assert!(s.contains("child_cap1_ok"), "missing child_cap1_ok:\n{s}");
    assert!(
        s.contains("st0=Just (Exited ExitSuccess) st1=Just (Exited ExitSuccess)"),
        "ForkProcTest unexpected status:\n{s}"
    );
}
