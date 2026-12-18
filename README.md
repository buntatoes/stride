# stride

[![License: GPL-3.0](https://img.shields.io/badge/License-GPL_3.0-red.svg)](LICENSE)

Cross-platform ABI and binary struct layout verifier built with **Scala 3** and **F# (.NET)**.

## Architecture

- **Scala 3 (`scala/`)**: Parses C struct/union/typedef headers (including `#pragma pack`, `__attribute__((packed))`, `_Alignas`, nested aggregates, arrays, and pointers), computes exact per-target layouts across `x86_64-sysv` (LP64), `x86_64-msvc` (LLP64), `aarch64-aapcs` (LP64), `i386-sysv` (ILP32), `i386-msvc` (ILP32), and `wasm32`, suggests optimal padding-reducing field reorderings, and diffs two header versions for breaking ABI shifts and cross-target divergences.
- **F# (`fsharp/`)**: Uses compile-time units of measure (`byte`, `bit`) to validate live hex/binary dumps against computed offsets (including detecting non-zero uninitialized padding leaks), generates ready-to-compile layout assertions for **C11** (`_Static_assert`), **Rust** (`offset_of!`), **F#** (`FieldOffset`), and **H** (`.hln`), renders color-coded SVG memory byte-maps, and serves an interactive ASP.NET Core inspector UI.

## Quick Start

```sh
# Build and run both Scala 3 and F# test suites
make test

# Inspect struct layouts across x86_64-sysv, x86_64-msvc, and aarch64-aapcs
./bin/stride inspect examples/v1.h --targets all --out /tmp/v1.json

# Suggest padding-saving field reorderings
./bin/stride optimize examples/v1.h --target x86_64-sysv

# Diff two header versions (exit code 1 on ABI break with --strict)
./bin/stride diff examples/v1.h examples/v2.h --targets x86_64-sysv,x86_64-msvc --out /tmp/diff.json --strict

# Generate C11 / Rust / F# / H compile-time offset assertions
./bin/stride codegen /tmp/v1.json --lang c11 --target x86_64-sysv

# Decode a live binary/hex dump and detect non-zero padding leaks
./bin/stride decode /tmp/v1.json --record WireHeader --hex "01 02 03 00 10 00 00 00"

# Render an SVG byte-map or launch the interactive web inspector
./bin/stride svg /tmp/v1.json --record FrameEvent --out /tmp/frame.svg
./bin/stride serve /tmp/v1.json --diff /tmp/diff.json --port 8089
```

## License

GNU General Public License v3.0 (GPL-3.0) — see [LICENSE](LICENSE).
