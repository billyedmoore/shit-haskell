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
cargo test
```

runs every crate's tests from a clean checkout, with nothing to build first. The integration
tests that run the compiler (in `crates/hsc/tests` and `crates/church/tests`) get it from
`hsc-testkit`, which builds `hsc` with its runtime archive for the profile the tests were built
with (`cargo test --release` tests a release hsc) and fails, rather than skips, if it cannot.

```sh
cargo test -p hsc --lib
cargo build -p difftest
./target/debug/difftest --hsc target/release/hsc --timeout 180 --work target/difftest tests/
```

The differential tester compares acceptance with GHC. A test can also supply a
`.diag` sidecar with one required fragment of hsc's diagnostics per line.
Use `-v` to see both compilers' diagnostics when a case fails.

For deterministic differential fuzzing against GHC (both batched runtime cases
and `-fno-code` front-end/type-system edge cases):

```sh
cargo build --release -p hsfuzz
./target/release/hsfuzz --hsc target/release/hsc --count 500 --seed 1 --out target/hsfuzz
./target/release/hsfuzz --hsc target/release/hsc --duration 30m --seed 1 --out target/hsfuzz
```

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
target/release/church help build            # or: church build --help
target/release/church build --dry-run       # print the plan, build nothing
```

The command line follows cabal-install 3.16: the same command names, flags and target syntax
(`all`, `pkg`, `./dir`, `pkg:exe:name`, `tests`, ...), with `church --help`, `church help CMD`
and `church CMD --help` laid out like cabal's. A mistyped command gets a "Maybe you meant"
suggestion. cabal commands church doesn't implement yet (`sdist`, `outdated`, `haddock`,
`configure`, `list`, `fetch`, `upload`, `gen-bounds`, `target`, `user-config`) fail with a
clear message instead of being guessed at. Unknown flags, and cabal flags church accepts but
ignores (e.g. `--enable-profiling`, `--only-dependencies`), print a warning instead of failing,
so existing scripts keep working; `-v0` silences them and `-v2` also lists harmless no-op flags.

When invoked via a `cabal` symlink (`argv[0] == "cabal"`), `church` acts as a drop-in
`cabal-install` replacement (`v2-*` / `new-*` aliases, `cabal.project`, `.local`, `.freeze`,
Hackage revisions, PubGrub CDCL dependency & automatic-flag solver, content-addressed store under
`~/.hsc/store/`, and native `Simple` / `Configure` / `Custom` build drivers).

