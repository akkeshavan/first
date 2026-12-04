# First Programming Language

First is a **functional-first programming language** that emphasizes pure functional programming while providing **controlled access to imperative features**. It features a strict distinction between pure functions and side-effecting interactions, strong typing with TypeScript-like expressiveness, and Haskell-style type classes.

## Install

### macOS

```bash
brew tap akkeshavan/first
brew install first-compiler
```

### Linux (x86\_64)

```bash
curl -sSfL https://raw.githubusercontent.com/akkeshavan/first/main/scripts/install-linux.sh | bash
```

Installs `firstc` and `fir` to `/usr/local/bin` (or `~/.local/bin` without sudo). Pre-built `.deb` packages are also available on the [Releases page](https://github.com/akkeshavan/first/releases).

Restart your shell and verify:

```bash
firstc --help
fir --help
```

### Windows *(coming soon)*

Native Windows binaries are on the roadmap. In the meantime, use [WSL 2](https://learn.microsoft.com/en-us/windows/wsl/install) (Windows Subsystem for Linux) with Ubuntu 22.04 or later, then follow the Linux install instructions above.

## Key Features

- **Functional-first**: Pure functions by default; side effects contained in `interaction` declarations
- **Dependent types**: `Vec<T,n>`, `Fin<n>`, Pi/Sigma types, dependent records, indexed inductive types
- **Refinement types**: `{x: T | predicate}` with call-site SMT checking via Z3
- **Theorem proving**: `theorem`/`axiom` declarations, 30+ tactics (`ring`, `omega`, `simp`, `induction`, …)
- **Compile-time metaprogramming**: `macro`/`quote`/`$` written in First itself; `Syntax` ADT
- **User-defined tactics**: `tactic Name { body; }` — reusable, module-exportable tactic sequences
- **Higher-kinded types**: `F<_>` kind annotations with arity checking
- **Strong type inference**: Static type checking with comprehensive type inference
- **Effect isolation**: Mutable state, loops, and I/O are restricted to `interaction` functions only
- **LSP + VS Code extension**: `first-lsp` with diagnostics, hover, go-to-def, completion
- **AI error explanations**: `firstc --ai-errors` explains compiler errors via Anthropic/OpenAI
- **Native performance**: LLVM backend; proofs erase to zero runtime overhead

## Language Principles

- **Pure functions by default**: Functions are pure unless explicitly marked as interactions
- **Explicit side effects**: Side effects are contained within interaction functions
- **Immutable by default**: Variables are immutable unless explicitly marked as mutable
- **Effect isolation**: Mutable state and loops are restricted to interaction functions only

---

## Build from source

For contributors or unsupported platforms.

### Clone

```bash
git clone https://github.com/akkeshavan/first.git
cd first
```

### macOS

```bash
brew install llvm cmake antlr4-cpp-runtime antlr
cmake -S . -B build -DCMAKE_BUILD_TYPE=Release
cmake --build build --parallel
# Install compiler + stdlib to /usr/local (makes `firstc` usable from anywhere)
sudo cmake --install build --component first
```

If you prefer not to install system-wide, you can run the compiler directly from the build
directory — just pass `--lib-path lib/` so it can find the standard library:

```bash
./build/bin/firstc --lib-path lib/ your_file.first
```

### Linux (Ubuntu 22.04 / Debian)

```bash
# System packages + LLVM 15
sudo apt-get update
sudo apt-get install -y build-essential cmake python3 python3-pip \
    software-properties-common default-jre wget zlib1g-dev
sudo add-apt-repository universe && sudo apt-get update
sudo apt-get install -y libantlr4-runtime-dev
wget -qO - https://apt.llvm.org/llvm.sh | sudo bash -s 15

# ANTLR 4.9.3 tool (matches the installed runtime)
wget -q https://www.antlr.org/download/antlr-4.9.3-complete.jar -O /opt/antlr-4.9.3-complete.jar
sudo bash -c 'printf "#!/usr/bin/env bash\nexec java -jar /opt/antlr-4.9.3-complete.jar \"\$@\"\n" > /usr/local/bin/antlr4 && chmod +x /usr/local/bin/antlr4'

# Configure and build
mkdir build && cd build
cmake .. -DCMAKE_BUILD_TYPE=Release -DCMAKE_INSTALL_PREFIX=/usr/local \
    -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
    -DFIRST_USE_GC=OFF -DBUILD_TESTS=ON -DBUILD_RUNTIME_TESTS=OFF
cmake --build .

# Install compiler, stdlib, and fir to /usr/local
sudo cmake --install . --component first
```

This installs `firstc` and `fir` to `/usr/local/bin/` and the standard library (`Prelude.first`, `Vec.first`, etc.) to `/usr/local/lib/first/`. The compiler auto-discovers stdlib relative to its own location — no `--lib-path` flag needed after installation.

**Test locally** (builds and tests on Mac + Ubuntu 22.04 + Debian 12 Docker containers):

```bash
./scripts/test-local.sh           # Mac + Docker Ubuntu + Docker Debian (68 checks each)
./scripts/test-local.sh --no-docker   # Mac only
./scripts/test-local.sh --ubuntu-only # Docker Ubuntu only
```

The Docker containers build the compiler from source, so this catches build breakage on each distro before it reaches CI. Docker images are built automatically on first run.

### Windows *(untested — community contributions welcome)*

> **Note:** These instructions have not been tested. Windows is not yet an officially supported platform. If you get it working, please open a PR with any fixes.

Prerequisites (install in this order):

1. **Visual Studio 2022** — install the "Desktop development with C++" workload from [visualstudio.microsoft.com](https://visualstudio.microsoft.com/)
2. **CMake** — `winget install Kitware.CMake` (or download from cmake.org)
3. **Java 21** (for ANTLR grammar generation) — `winget install Microsoft.OpenJDK.21`
4. **LLVM 17** — download the Windows installer (`LLVM-17.x.x-win64.exe`) from [releases.llvm.org](https://releases.llvm.org/) and install to `C:\Program Files\LLVM`
5. **Z3** *(optional — enables refinement type checking)* — download the `z3-*-x64-win.zip` from [github.com/Z3Prover/z3/releases](https://github.com/Z3Prover/z3/releases) and unzip to e.g. `C:\z3`

**Build ANTLR4 C++ runtime from source** (no Windows package exists):

```bat
git clone --depth 1 -b 4.9.3 https://github.com/antlr/antlr4
cmake -S antlr4\runtime\Cpp -B antlr4-build ^
    -DCMAKE_BUILD_TYPE=Release ^
    -DCMAKE_INSTALL_PREFIX=antlr4-install ^
    -DANTLR4_INSTALL=ON
cmake --build antlr4-build --config Release --parallel
cmake --install antlr4-build --config Release
```

**Configure and build First:**

```bat
cmake -S . -B build ^
    -DCMAKE_BUILD_TYPE=Release ^
    -DLLVM_DIR="C:/Program Files/LLVM/lib/cmake/llvm" ^
    -Dantlr4-runtime_DIR="antlr4-install/lib/cmake/antlr4-runtime" ^
    -DBUILD_TESTS=ON
cmake --build build --config Release --parallel
```

**Install compiler and standard library:**

```bat
cmake --install build --config Release --prefix "C:\first"
```

This copies `firstc.exe` to `C:\first\bin\` and the standard library (`Prelude.first`, `Vec.first`, etc.) to `C:\first\lib\first\`. The compiler auto-discovers the stdlib relative to its own location, so no extra flags are needed once installed. Add `C:\first\bin` to your `PATH`.

If you don't want to install, you can run the compiler from the build directory and point it at the stdlib manually:

```bat
build\bin\Release\firstc.exe --lib-path lib\ your_file.first
```

The **fir** project manager is at `tools\fir` (requires a Bash-compatible shell such as Git Bash or WSL).

## Run all tests

From the repository root, after building:

```bash
cd build
ctest --output-on-failure
```

This runs the compiler unit tests and (if enabled) runtime tests. You can also run the compiler test executable directly:

```bash
./build/bin/test_compiler
```

## Run all examples

Each subdirectory under **examples/** (e.g. **chapter-01-hello**, **chapter-03-modules**) is a First project with a **fir.json** and **src/main.first**.

**Using the local build** (compiler in `build/bin/firstc`):

```bash
./examples/run-all-local.sh
```

Run this from the repository root. It builds and runs every example using the compiler and runtime from **build/**.

**Using the Homebrew-installed compiler**:

```bash
./examples/run-all-brew.sh
```

Requires `brew install --HEAD first-compiler`. Uses the globally installed **firstc** and runs all examples.

To run a single example:

```bash
cd examples/chapter-01-hello
fir build
fir run
```

(Use `./tools/fir` if **fir** is not on your PATH.)

---

## Documentation

See the [Language Specification](./docs/First-Language-Specification.md) for complete documentation on the First programming language.

The grammar definition is available in [First.g4](./docs/First.g4) (ANTLR4 format).

## Project Status

This project is in active development. The language specification and grammar are defined, and the compiler implementation is underway.

## License

[To be determined]
