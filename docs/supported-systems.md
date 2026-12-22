# Supported Systems

This page says which systems can run the Roc compiler, which systems can run
the programs it builds, and what you need to build the compiler yourself. These
are three separate questions with different answers. For example, the compiler
needs macOS 15, but the programs it builds run on macOS 11.

This page describes the version of Roc it is stored with. For the requirements
of a release, read this file at that release's tag. For a nightly, read it at
the commit in the nightly's name.

## Running the Compiler

These are the systems with a prebuilt compiler:

| System | Minimum version | CPU |
| --- | --- | --- |
| Linux x86-64 | kernel 5.10 | any x86-64 CPU |
| Linux arm64 | kernel 5.10 | Armv8.0-A with SHA-256 |
| macOS on Apple Silicon | macOS 15 | any Apple Silicon Mac |
| macOS on Intel | macOS 15 | any Intel Mac that runs macOS 15 |
| Windows x86-64 | Windows 10 | any x86-64 CPU |

The Linux and Windows minimums are the oldest versions supported by the
[Zig](https://ziglang.org) standard library that the compiler is built with. The
oldest versions we run tests on are newer: Ubuntu 22.04 on x86-64, Ubuntu 24.04
on arm64, and Windows Server 2022.

The Linux compiler is a static executable, so it doesn't matter which libc your
distribution uses, or how old it is. Alpine works the same way Ubuntu does.

On arm64, the compiler needs the CPU's SHA-256 instructions. Apple Silicon, AWS
Graviton, Ampere, and the Raspberry Pi 5 have them. The Raspberry Pi 4 and
earlier don't, so the compiler doesn't run on them, but programs built with Roc
can (see [CPU Levels](#cpu-levels)). To check a Linux machine:

```sh
grep -m1 -ow sha2 /proc/cpuinfo
```

This prints `sha2` if the CPU has the instructions, and nothing if it doesn't.

There is no prebuilt compiler for Windows on arm64. You can
[build one from source](#building-the-compiler), or build programs for it from
another system. The compiler doesn't run on FreeBSD, NetBSD, or OpenBSD, but it
can build programs for them.

## Running Programs Built with Roc

Any system that runs the compiler can build programs for every target here. You
don't need the target's SDK, C compiler, or libc installed.

| Target | Runs on |
| --- | --- |
| `x64musl`, `arm64musl`, `arm32musl` | Linux, with no libc needed |
| `x64glibc`, `arm64glibc`, `x64linux`, `arm64linux`, `arm32linux` | Linux with glibc |
| `x64mac`, `arm64mac` | macOS 11 or later |
| `x64win`, `arm64win` | Windows 10 or later, for hosts built with MSVC |
| `x64mingw`, `arm64mingw` | Windows 10 or later, for hosts built with MinGW |
| `x64freebsd`, `x64netbsd`, `x64openbsd` | FreeBSD, NetBSD, and OpenBSD |
| `x64elf` | x86-64 with no operating system |
| `wasm32` | WebAssembly engines |

A platform chooses which of these targets it supports, and its host can need
more than this table says, such as a newer operating system or a shared library.
Check your platform's documentation too.

Programs for the `arm32*` targets can only be built with `--opt=dev`, which is
their default.

### CPU Levels

Most targets come in two CPU levels. The default level is faster, and a `v1`
target runs on older CPUs:

| Target | CPU it needs |
| --- | --- |
| `x64*` | x86-64-v3, AES-NI, and PCLMULQDQ: Intel Haswell (2013) and later, or any AMD Zen |
| `x64v1*` | any x86-64 CPU |
| `arm64*` | Armv8.0-A with AES, SHA-256, and DotProd: most arm64 servers, and the Raspberry Pi 5 |
| `arm64v1*` | any Armv8.0-A CPU, including the Raspberry Pi 3 and 4 |
| `arm64mac` | any Apple Silicon Mac |
| `arm32*` | any ARMv7-A CPU with VFPv3-D32 and NEON, including the Raspberry Pi 2, 3, 4, and 5 |
| `wasm32` | an engine with 128-bit SIMD |
| `wasm32v1` | any WebAssembly 1.0 engine |

When you don't pass `--target`, `roc` picks the level that the machine you're
building on can run. If you're building a program to run on other people's
machines, choose the level yourself:

```sh
roc build --target=x64v1musl app.roc
```

A program started on a CPU below its level is killed with `Illegal instruction`.
It can't report the problem first, because the instructions can be anywhere in
it. The exception is a 32-bit Arm program built without a platform, which checks
the CPU when it starts and says what is missing.

## Building the Compiler

[Building from source](../BUILDING_FROM_SOURCE.md) has the steps. You can build
on any system in [the first table](#running-the-compiler), or on Windows arm64.

You need Zig 0.17.1, about 7 GB of free memory, and 4 GB of free disk space.
That's what a clean `zig build build-release` used on x86-64 Linux with 8
parallel jobs. Zig keeps the output of every build in `.zig-cache`, so running
other builds and the tests takes more disk space over time.

Two different options choose a CPU, and they don't affect each other:

- `zig build -Dcpu=...` changes which CPUs the `roc` executable itself runs on.
- `roc build --target=...` changes which CPUs a program built with Roc runs on.

## Other Systems

Only the systems above are tested, so they are the only ones we support. Roc is
open source, though, and you're welcome to keep a fork or a patch that supports
something else. These are the places to start:

- `getReleaseTargetQuery` in [`build.zig`](../build.zig) chooses what the
  released compiler is built for.
- `compiler_host` in [`src/target/mod.zig`](../src/target/mod.zig) has the
  compiler's own macOS version and CPU features.
- `RocTarget` in the same file lists every target, and its `cpuContract` says
  which CPU features each one uses.
- [roc-bootstrap](https://github.com/roc-lang/roc-bootstrap) builds LLVM, LLD,
  and Binaryen. A system it doesn't cover needs its own build of them, which you
  can pass with `-Droc-deps-path`.

If you distribute a compiler with different requirements, please say so in its
documentation, so that people know which one they have. The `#contributing`
channel on [Roc Zulip](https://roc.zulipchat.com) is a good place to ask
questions about a port.
