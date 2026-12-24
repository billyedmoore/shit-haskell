//! Integration tests for native SMP multi-core RTS (`-threaded`, `+RTS -N[k]`,
//! `-with-rtsopts=-N[k]`, `HSC_CAPABILITIES`, `setNumCapabilities`, `forkOn`,
//! `threadCapability`, `rtsSupportsBoundThreads`, safe FFI under GC, and `hsc --info`).

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

const HSC: &str = env!("CARGO_BIN_EXE_hsc");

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

#[test]
fn info_reports_smp_and_threaded_way() {
    let out = Command::new(HSC).arg("--info").output().expect("run hsc --info");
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

main :: IO ()
main = do
  args <- getArgs
  c0 <- getNumCapabilities
  putStrLn ("init=" ++ show c0 ++ " bound=" ++ show rtsSupportsBoundThreads ++ " args=" ++ show args)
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

    let compile = |extra: &[&str], out_path: &Path| {
        let st = Command::new(HSC)
            .current_dir(repo_root())
            .args(["--native", "-O1"])
            .args(extra)
            .arg(&src)
            .arg("-o")
            .arg(out_path)
            .output()
            .expect("compile SmpTest.hs");
        assert!(
            st.status.success(),
            "hsc compile {:?} failed:\nstdout: {}\nstderr: {}",
            extra,
            String::from_utf8_lossy(&st.stdout),
            String::from_utf8_lossy(&st.stderr)
        );
    };

    compile(&["-threaded"], &exe_threaded);
    compile(&["-threaded", "-with-rtsopts=-N4"], &exe_rtsopts);
    compile(&[], &exe_unthreaded);

    // 1. Default unthreaded binary: 1 cap, rtsSupportsBoundThreads == False.
    let out = Command::new(&exe_unthreaded).output().expect("run unthreaded");
    assert!(out.status.success());
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=1 bound=False args=[]"), "unthreaded stdout:\n{s}");

    // 2. Threaded binary with +RTS -N4 -RTS a b: 4 caps, bound=True, RTS args stripped.
    let out = Command::new(&exe_threaded)
        .args(["+RTS", "-N4", "-RTS", "a", "b"])
        .output()
        .expect("run +RTS -N4");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=4 bound=True args=[\"a\",\"b\"]"), "+RTS -N4 stdout:\n{s}");
    assert!(s.contains("DONE"));

    // 3. Threaded binary with HSC_CAPABILITIES=3.
    let out = Command::new(&exe_threaded)
        .env("HSC_CAPABILITIES", "3")
        .output()
        .expect("run HSC_CAPABILITIES=3");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=3 bound=True args=[]"), "HSC_CAPABILITIES=3 stdout:\n{s}");

    // 4. -with-rtsopts=-N4 baked into binary.
    let out = Command::new(&exe_rtsopts).arg("baked").output().expect("run -with-rtsopts=-N4");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=4 bound=True args=[\"baked\"]"), "-with-rtsopts stdout:\n{s}");

    // 5. Dynamic setNumCapabilities 4 starting from -N1.
    let out = Command::new(&exe_threaded)
        .args(["+RTS", "-N1", "-RTS", "upgrade"])
        .output()
        .expect("run setNumCapabilities upgrade");
    assert!(out.status.success(), "stderr: {}", String::from_utf8_lossy(&out.stderr));
    let s = String::from_utf8_lossy(&out.stdout);
    assert!(s.contains("init=1 bound=True args=[\"upgrade\"]"), "upgrade stdout:\n{s}");
    assert!(s.contains("upgraded=4"), "upgrade stdout:\n{s}");
    assert!(s.contains("DONE"));
}
