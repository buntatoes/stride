# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [Unreleased]

### Added

- Unified `bin/stride` CLI wrapper (`inspect`, `optimize`, `diff`, `codegen`, `decode`, `svg`, `serve`) and `Makefile` build and test targets.
- Scala 3 C header parser and layout engine (`scala/`) supporting structs, unions, typedefs, `#pragma pack`, `__attribute__((packed))`, `_Alignas`, nested aggregates, arrays, and pointers across `x86_64-sysv`, `x86_64-msvc`, `aarch64-aapcs`, `i386-sysv`, `i386-msvc`, and `wasm32`.
- Padding-saving field reordering suggestions (`optimize`) and cross-version/cross-target ABI diffing (`diff`) with `--strict` failure exits.
- F# (.NET) verification and visualization tools (`fsharp/`) using compile-time `byte` and `bit` units of measure for hex/binary dump decoding with non-zero padding leak detection, compile-time offset assertion generation for C11, Rust, F#, and H (`.hln`), SVG byte-map rendering, and an interactive ASP.NET Core inspector UI.
- Sample C headers (`examples/v1.h`, `examples/v2.h`) and unit test suites in Scala 3 (`scala/StrideTests.scala`) and F# (`fsharp/Tests.fs`).

### Changed

- Relicensed under GNU General Public License v3.0 (`LICENSE`).
- Targeted `.NET 10` (`net10.0`) LTS in `fsharp/Stride.fsproj`, `Makefile`, and `bin/stride`.
