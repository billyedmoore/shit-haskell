fn main() {
    // Programs' C code (loaded as a shared library by interpreted programs, which run in a copy of
    // this binary) calls foreign exports through the runtime's `hsc_fexport_call`.
    println!("cargo:rustc-link-arg-bin=hsc=-Wl,-u,hsc_fexport_call");
    println!("cargo:rustc-link-arg-bin=hsc=-Wl,--export-dynamic-symbol=hsc_fexport_call");
}
