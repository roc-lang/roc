# Build

This directory contains helpers for building the Roc compiler and its associated tools.

The scripts and utilities here are responsible for:

- **Module Management**: Managing the compilation of Zig modules through `modules.zig`, which defines dependencies and module relationships
- **Tracy Profiler Integration**: Setting up integration with the [Tracy profiler](https://github.com/wolfpld/tracy) for performance analysis through `tracy.zig`
- **LLVM Integration**: C++ bindings for LLVM integration through `zig_llvm.cpp` and `zig_llvm.h`
- **LLVM host tools**: `bti_object.zig` prepares ARM objects with branch protection. `prune_llvm_runtime.zig` keeps only the compiler-rt definitions reachable from the native runtime ABI, including calls made after IR optimization.
- **Build System**: Coordinating the build process across all compiler modules and their dependencies

`downstream_package.zig` validates the fetched Zig package through a separate
compiler consumer. `build-test-downstream-package` prepares and builds it;
`run-test-downstream-package` executes it. Both participate in MiniCI.
