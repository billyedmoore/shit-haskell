//! Package archives that define the same C symbol (a package and its fork carrying the same C
//! file: hourglass and time-hourglass's `hourglass_clock_calendar`). GHC links archives lazily,
//! so only one copy is taken; hsc links every object of a package archive, and must take one too:
//! in a program, and in the library of C code its splices call.

use std::path::Path;
use std::process::Command;

/// The compiler, with its runtime beside it (`cargo test` alone does not put it there).
fn hsc() -> &'static Path {
    &hsc_testkit::toolchain().hsc
}

fn run(cmd: &mut Command) -> String {
    let out = cmd.output().expect("command runs");
    assert!(out.status.success(), "{cmd:?}: {}{}", String::from_utf8_lossy(&out.stdout), String::from_utf8_lossy(&out.stderr));
    String::from_utf8_lossy(&out.stdout).into_owned()
}

fn archive(dir: &Path, name: &str, src: &str) -> String {
    let c = dir.join(format!("{name}.c"));
    std::fs::write(&c, src).unwrap();
    let o = dir.join(format!("{name}.o"));
    run(Command::new("gcc").args(["-c", "-fPIC", "-o"]).arg(&o).arg(&c));
    let a = dir.join(format!("lib{name}.a"));
    run(Command::new("ar").arg("rcs").arg(&a).arg(&o));
    a.display().to_string()
}

#[test]
fn duplicate_symbols_across_package_archives_link() {
    let dir = std::env::temp_dir().join(format!("hsc-c-archives-{}", std::process::id()));
    let _ = std::fs::remove_dir_all(&dir);
    std::fs::create_dir_all(&dir).unwrap();
    let a = archive(&dir, "pkga", "int dup_value(void) { return 7; }\nint only_a(void) { return 1; }\n");
    let b = archive(&dir, "pkgb", "int dup_value(void) { return 7; }\nint only_b(void) { return 2; }\n");
    std::fs::write(
        dir.join("Ffi.hs"),
        r#"module Ffi where

import Foreign.C.Types (CInt (..))

foreign import ccall unsafe "only_a" onlyA :: IO CInt
foreign import ccall unsafe "only_b" onlyB :: IO CInt
foreign import ccall unsafe "dup_value" dupValue :: IO CInt
"#,
    )
    .unwrap();
    std::fs::write(
        dir.join("Main.hs"),
        r#"{-# LANGUAGE TemplateHaskell #-}
module Main where

import Ffi
import Language.Haskell.TH.Syntax (lift, runIO)

main :: IO ()
main = do
  xs <- sequence [onlyA, onlyB, dupValue]
  print (map fromIntegral xs :: [Int])
  print ($(runIO (fmap fromIntegral dupValue) >>= lift) :: Int)
"#,
    )
    .unwrap();
    let exe = dir.join("prog");
    run(Command::new(hsc())
        .current_dir(&dir)
        .args(["-package", "template-haskell", "Main.hs", "-o"])
        .arg(&exe)
        .arg(&a)
        .arg(&b));
    assert_eq!(run(&mut Command::new(&exe)), "[1,2,7]\n7\n");
    let _ = std::fs::remove_dir_all(&dir);
}
