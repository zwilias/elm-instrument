# Verified Linux/arm64 build

This note records a build of source commit
`63e15bb5ec5f812e248e61b6944189fa4a0aee4e`, performed on 2026-11-29. No source
code or `elm-instrument.cabal` changes were required. The build did require two
explicit dependency overrides because the existing bounds excluded the
available GHC toolchain.

## Toolchain

- GHCup 0.2.6.2, installed locally without root.
- GHC 8.10.7, from the official `ghc-8.10.7-aarch64-deb10-linux.tar.xz`.
- Cabal-install 3.10.2.0, from the official aarch64 binary.
- LLVM 12.0.1, from `clang+llvm-12.0.1-aarch64-linux-gnu.tar.xz`, SHA-256
  `3d4ad804b7c85007686548cbc917ab067bf17eaedeab43d9eb83d3a683d8e9d4`.
- Ubuntu `libtinfo5` 6.2-0ubuntu2.1 and `libnuma1`/`libnuma-dev`
  2.0.19-1build1.
- Hackage index state 2026-11-29T11:43:27Z.

GHCup did not offer a GHC 8.8.4 aarch64 bindist for this measurement. Cabal
3.4.1.0 was considered first but was not used because GHCup issued a security
warning for it.

## Build

Make GHC 8.10.7 and Cabal 3.10.2.0 active and provide LLVM 12.0.1 plus the two
runtime libraries. Then run from the source checkout:

```sh
cabal build exe:elm-instrument \
  --builddir="$PWD/.build/dist-newstyle" \
  --jobs=2 \
  --constraint="optparse-applicative ==0.15.1.0" \
  --constraint="json ==0.10" \
  --allow-newer=elm-instrument:optparse-applicative \
  --allow-newer=elm-instrument:json
```

These overrides relax only the two outdated bounds for this build. They are
explicit inputs to the build rather than silent source changes and should be
reviewed as such.

## Verification

The resulting binary reported `elm-instrument 0.0.7-2-g63e15bb5` and was an
`ELF 64-bit LSB executable, ARM aarch64` (`readelf` reported `Machine:
AArch64`). Its size was approximately 39 MB and its SHA-256 was:

```text
6490a5b12364c068fd6ea60ec98ae7ec48859256f5e32532876a65e0ade40db5
```

The binary started without the build toolchain or a modified
`LD_LIBRARY_PATH`. Using this binary, the companion `elm-coverage` changes
passed all four existing tests, including the end-to-end run, without x86
emulation. Both npm audits of those changes reported zero known
vulnerabilities.

This note contains no binary and changes no production code. It provides a
reproducible record for a future native release or CI route.
