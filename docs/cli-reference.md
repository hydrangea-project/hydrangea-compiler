# Hydrangea CLI reference

Build commands, backend notes, compiler flags, and extended examples.

## Building

### Prerequisites

- GHC 9.4+ and Cabal
- A C compiler with OpenMP support if you want parallel generated C
- On macOS, Xcode command-line tools for the Metal backend (`xcrun`, `clang`, Metal toolchain)

### Cabal commands

```bash
# Build the compiler
cabal build

# Run the compiler
cabal run hydrangea-compiler -- [flags] [file.hyd]

# Run tests
cabal test

# Clean build artifacts
cabal clean
```

### Nix

```bash
# Enter a development shell with GHC, Cabal, Alex, Happy, and GCC/OpenMP
nix develop

# Build the wrapped compiler package
nix build .#hydrangea-compiler

# Run the compiler with GCC selected for generated C/OpenMP builds
nix run .#hydrangea-compiler -- examples/dot.hyd
```

Inside `nix develop`, the shell sets `CC` to the Nix-provided GCC so that generated parallel C can be built with `-fopenmp`. This matters most on macOS, where the system clang does not support OpenMP.

### Dev container

The repository includes a `.devcontainer/` setup for editors such as VS Code. It provides GHC 9.10.1, Cabal, GCC, Node.js, npm, OpenMP support through GCC, and `z3`.

When the workspace is opened in the dev container from VS Code, the container also prepares and installs the local `vscode-hydrangea` extension so `.hyd` files pick up syntax highlighting from the repository's tree-sitter grammar.

## Backends

Hydrangea has two code generation targets.

### C backend

The C backend is the primary path. It produces C99 code with:

- SIMD vectorization via SIMDE intrinsics, configurable with `--simd-width=<n>`
- OpenMP parallelization for multi-core CPU execution
- Exportable kernels with a stable C ABI via `--export-kernel=<name>`
- Benchmark scaffolding via `--benchmark=<name>`

### Apple Metal backend

The Metal backend generates MSL (Metal Shading Language) compute kernels and drives the Metal toolchain with `xcrun metal` and `xcrun metallib`.

It supports:

- Multi-kernel dispatch when a program lowers to several GPU-eligible procedures
- Atomic scatter-add for `int` and `float`
- 1-D parallel and vector-map kernels
- Scalar and 1-D array inputs and outputs
- Inner serial loops and conditionals inside the kernel body
- Export mode via `--export-metal-kernel=<name>` for embedding in larger applications

Limitations:

- No dynamic allocation inside kernels
- No `RFlatToNd` or `RNdToFlat` inside kernel bodies
- No 2-D or higher-dimensional index spaces
- CPU-side OpenMP parallelization is skipped when using the Metal backend

## Command-line usage

```bash
hydrangea-compiler [flags] [file]
```

If no file is provided, Hydrangea reads from stdin.

### Inspection and output flags

| Flag | Description |
|------|-------------|
| `--interp` | Interpret the program instead of compiling generated C and running it |
| `--print-fused` | Print the fused AST after array-fusion optimization |
| `--print-cfg` | Print the optimized control-flow graph |
| `--print-cfg-raw` | Print the unoptimized control-flow graph |
| `--print-polyhedral-scops` | Print the static control parts (SCoPs) the polyhedral pass finds |
| `--emit-c` | Print generated C code to stdout |
| `--output-c=<file>` | Write generated C code to a file |
| `--output-h=<file>` | Write the generated export header to a file; requires `--export-kernel` |
| `--compile-only` | Compile generated C to a binary, but do not execute it |
| `--cflags=<flags>` | Extra flags for the C compiler, e.g. `--cflags=-DHYD_RC_CHECK` to enable the runtime's reference-count checker |
| `--keep-c` | Keep intermediate `hydrangea_out.c` and `hydrangea_out` artifacts in the current directory |
| `--keep-metal` | Keep intermediate Metal artifacts in the current directory as `hydrangea_out.metal` and `hydrangea_out.m` |

### Program selection and optimization flags

| Flag | Description |
|------|-------------|
| `--main` | Keep only declarations reachable from the final top-level `main` binding. This is the default, so the program's last binding must be named `main` |
| `--all-top-level-procs` | Preserve every top-level declaration instead of pruning to `main` |
| `--no-parallel` | Disable OpenMP-oriented parallelization and compile generated C without `-fopenmp` |
| `--tiling` | Tile loop nests in the CFG optimization pipeline, keeping their original loop order (default: off) |
| `--polyhedral` | Reschedule loop nests with the polyhedral optimizer and tile the result, including temporal tiling of `iterate` stencils; implies `--tiling` |
| `--explicit-vectorization` | Opt in to explicit SIMD lowering (`RVec*` IR / intrinsic-based C emission) on the C backend (default: off) |
| `--no-solver-check` | Skip static bounds checking |
| `--no-fusion` | Skip array fusion |
| `--materialize` | Skip fusion and write every intermediate array to memory, as a baseline for measuring fusion |
| `--no-guard-bounds` | Run guarded loops over their full bounds instead of only the iterations their guard admits |
| `--simd-width=<n>` | Select the SIMD vector width used by the C backend (default: `4`) |
| `--prune-dead-procs` | Prune unused generated procedures during code generation |
| `--kernel=<name>` | Assert that the named top-level kernel fully fused away references to other original top-level bindings; fail if fusion leaves dependencies behind |
| `--metal-kernel=<name>` | When using `--metal`, choose which lowered procedure should be emitted as the Metal kernel; otherwise the backend selects a candidate automatically |

### Export, backend, and benchmarking flags

| Flag | Description |
|------|-------------|
| `--export-kernel=<name>` | Export a named zero-argument top-level kernel with a stable C ABI; requires `--emit-c` or `--output-c` |
| `--cc=<compiler>` | Use a specific C compiler for generated code; otherwise the CLI uses `$CC` or falls back to `cc` |
| `--benchmark=<name>` | Generate benchmark scaffolding for the named zero-argument top-level procedure and report timing statistics; implies `--prune-dead-procs` |
| `--bench-warmup=<n>` | Use `n` warmup iterations for `--benchmark` (default: `3`) |
| `--bench-iters=<n>` | Use `n` timed measurement iterations for `--benchmark` (default: `10`) |
| `--metal` | Use the Apple Metal backend instead of the default C backend |
| `--export-metal-kernel=<name>` | With `--metal`, write the named kernel's Metal source and an Objective-C harness for embedding instead of running it; requires `--output-c=<file>` for the harness |
| `--output-metal=<file>` | Where `--export-metal-kernel` writes the Metal source (default: the `--output-c` path with a `.metal` extension) |
| `--no-multi-kernel` | With `--metal`, emit a single kernel instead of one per GPU-eligible procedure |

### Interactive program (app) flags

These compile a program that defines `view` (and optionally `init` and `step`) as an interactive app; see [Interactive graphics](graphics.md).

| Flag | Description |
|------|-------------|
| `--app` | Compile the program as an app and run it in an SDL2 window (needs `sdl2-config` or `pkg-config sdl2`) |
| `--app-frames=<n>` | Run the app without a window for `n` frames and write each as a PPM image; implies `--app` |
| `--app-out=<dir>` | Where `--app-frames` writes `frame_NNNN.ppm` (default: the current directory; created if missing) |
| `--app-every=<k>` | With `--app-frames`, write only every `k`-th frame, plus the last |
| `--mouse=<x>,<y>` | With `--app-frames`, hold the mouse button down at pixel `(x, y)` for the whole run |
| `--size=<w>x<h>` | The framebuffer size the app is given as `width` and `height` (default: `640x480`) |
| `--scale=<k>` | With `--app`, the initial window scale (default: `1`) |
| `--app-exe=<path>` | Keep the built app executable at `path`; with `--compile-only`, build it without running |

With `--app`, `--output-c=<file>` writes the program and its app glue (see `runtime/hyd_app.h`) instead of building it, for use with a host of your own.

Without `--interp`, the default mode type-checks, compiles, and runs the selected program. By default this uses the C backend; `--metal` switches to the Metal backend.

## Examples

```bash
# Interpret a program
cabal run hydrangea-compiler -- --interp examples/simple.hyd

# Generate and display C code
cabal run hydrangea-compiler -- --emit-c examples/mat_mul.hyd

# Generate C with a narrower SIMD width
cabal run hydrangea-compiler -- --emit-c --simd-width=2 examples/mat_mul.hyd

# Opt in to tiling and explicit vector lowering
cabal run hydrangea-compiler -- \
  --emit-c \
  --tiling \
  --explicit-vectorization \
  examples/mat_mul.hyd

# Validate that a fused kernel has no remaining top-level dependencies
cabal run hydrangea-compiler -- --kernel=main examples/scatter_parallel_privatized.hyd

# Export a kernel plus generated header for C/C++ embedding
cabal run hydrangea-compiler -- \
  --all-top-level-procs \
  --output-c=/tmp/scene.c \
  --output-h=/tmp/scene.h \
  --export-kernel=voxel_scene \
  demo/voxel_ppm/voxel_scene.hyd

# Generate benchmark-enabled C for a zero-argument kernel
cabal run hydrangea-compiler -- \
  --all-top-level-procs \
  --emit-c \
  --benchmark=voxel_scene \
  --bench-warmup=5 \
  --bench-iters=20 \
  demo/voxel_ppm/voxel_scene.hyd

# Compile and run from the `main` entrypoint
cabal run hydrangea-compiler -- examples/mat_mul.hyd

# Preserve all top-level procedures
cabal run hydrangea-compiler -- --all-top-level-procs examples/mat_mul.hyd

# Print the optimized CFG
cabal run hydrangea-compiler -- --print-cfg examples/dot.hyd

# Compile without parallelization
cabal run hydrangea-compiler -- --no-parallel examples/mat_mul.hyd

# Force a specific C compiler
cabal run hydrangea-compiler -- --cc=gcc-15 examples/mat_mul.hyd

# Run the Metal backend on macOS
cabal run hydrangea-compiler -- --metal examples/scatter_parallel_atomic.hyd

# Select a specific Metal kernel and keep the generated sources
cabal run hydrangea-compiler -- \
  --metal \
  --metal-kernel=main \
  --keep-metal \
  --compile-only \
  examples/scatter_parallel_atomic.hyd

# Build the voxel PPM demo
demo/voxel_ppm/build.sh

# Render the same demo at a larger output size
demo/voxel_ppm/build.sh /tmp/voxel_demo.ppm 128

# Build and run the SDL ray tracing demo
demo/ray_sdl/build.sh
demo/ray_sdl/out/ray_sdl

# Build and run the scan-family SDL demo
demo/scan_sdl/build.sh
demo/scan_sdl/out/scan_sdl

# Build and run the Metal-backed SDL ray tracing demo on macOS
demo/ray_sdl/metal_build.sh
demo/ray_sdl/out/ray_sdl_metal
```

## Running tests

```bash
# Run all tests
cabal test

# Run with verbose output
cabal test --test-show-details=always

# Run a specific test module
cabal test --test-options='--match Lexer'

# Run a specific test by name
cabal test --test-options='--match "tokenizes identifiers"'
```
