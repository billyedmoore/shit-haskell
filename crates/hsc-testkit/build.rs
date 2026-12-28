fn main() {
    // The target triple the tests are built for: with an explicit `--target`, Cargo puts them under
    // `<target-dir>/<triple>/`, and the toolchain has to be built with the same `--target` to be
    // found already compiled there.
    println!("cargo:rustc-env=HSC_TESTKIT_TARGET={}", std::env::var("TARGET").unwrap());
    println!("cargo:rerun-if-changed=build.rs");
}
