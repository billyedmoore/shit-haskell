# hsc

A Haskell compiler written in Rust, targeting GHC 9.12.2 compatibility.

## Build

```sh
cargo build --release -p hsc
```

## Usage

```sh
target/release/hsc Main.hs -o main
target/release/hsc --native Main.hs -o main
target/release/hsc --native -O2 Main.hs -o main   # -O0, -O1 (default), -O2 as GHC's
target/release/hsc --runghc Main.hs
target/release/hsc -fno-code Main.hs
target/release/hsc --install-ghc-shims DIR
```

## Test

```sh
cargo test -p hsc --lib
cargo build -p difftest
./target/debug/difftest --hsc target/release/hsc --timeout 180 --work target/difftest tests/
```

The differential tester compares acceptance with GHC. A test can also supply a
`.diag` sidecar with one required fragment of hsc's diagnostics per line.
Use `-v` to see both compilers' diagnostics when a case fails.

## CHURCH (`church`) — Drop-In `cabal` Replacement

**CHURCH** (**C**abal **H**ates **U**s **R**unning **C**ustom **H**askell) is a standalone Rust
build tool and Hackage package manager in `crates/church` that drives `hsc` natively with
**zero GHC and zero Haskell `cabal-install` dependency**.

```sh
cargo build --release --workspace
target/release/church update
target/release/church build all
target/release/church run
target/release/church test
target/release/church freeze
target/release/church install ShellCheck
target/release/church --install-shims DIR   # symlinks DIR/cabal -> church
```

When invoked via a `cabal` symlink (`argv[0] == "cabal"`), `church` acts as a drop-in
`cabal-install` replacement (`v2-*` / `new-*` aliases, `cabal.project`, `.local`, `.freeze`,
Hackage revisions, PubGrub CDCL dependency & automatic-flag solver, content-addressed store under
`~/.hsc/store/`, and native `Simple` / `Configure` / `Custom` build drivers).

