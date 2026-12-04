#!/usr/bin/env bash
# scripts/test-local.sh — Full regression suite using the locally built compiler.
#
# Run this after ANY change to the compiler source, before pushing or releasing.
# Always uses BUILD_DIR/bin/firstc (never the installed version).
#
# Usage:
#   ./scripts/test-local.sh                 # Mac + Linux arm64 Docker (default)
#   ./scripts/test-local.sh --no-build      # skip cmake rebuild
#   ./scripts/test-local.sh --no-mathlib    # skip first-mathlib modules
#   ./scripts/test-local.sh --no-docker     # Mac only
#   ./scripts/test-local.sh --amd64         # also run amd64 Docker (slow on Apple Silicon)
#   ./scripts/test-local.sh --quick         # unit + feature tests only (~2s)
#
# Environment overrides:
#   BUILD_DIR        path to build directory (default: $PROJECT/build)
#   PACKAGES_TESTS   path to packages-tests repo
#   FIRST_EXAMPLES   path to first-examples repo
#   FIRST_MATHLIB    path to first-mathlib repo
#   FIRST_PACKAGES   path to first-packages repo
#
# Exit code: 0 = all tests passed, 1 = one or more failures.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"

# ── External repo paths (override via env) ────────────────────────────────────
PACKAGES_TESTS="${PACKAGES_TESTS:-$PROJECT/../packages-tests}"
FIRST_EXAMPLES="${FIRST_EXAMPLES:-$PROJECT/../first-examples}"
FIRST_MATHLIB="${FIRST_MATHLIB:-$PROJECT/../first-mathlib}"
FIRST_PACKAGES="${FIRST_PACKAGES:-$PROJECT/../first-packages}"
# Resolve to absolute paths
PACKAGES_TESTS="$(cd "$PACKAGES_TESTS" 2>/dev/null && pwd || echo "$PACKAGES_TESTS")"
FIRST_EXAMPLES="$(cd "$FIRST_EXAMPLES" 2>/dev/null && pwd || echo "$FIRST_EXAMPLES")"
FIRST_MATHLIB="$(cd "$FIRST_MATHLIB" 2>/dev/null && pwd || echo "$FIRST_MATHLIB")"
FIRST_PACKAGES="$(cd "$FIRST_PACKAGES" 2>/dev/null && pwd || echo "$FIRST_PACKAGES")"

# ── Build directory (overridable so Docker inner runs use the Linux binary) ───
BUILD_DIR="${BUILD_DIR:-$PROJECT/build}"
FIRSTC="$BUILD_DIR/bin/firstc"
FIR_BIN="$BUILD_DIR/bin/fir"
LIB_DIR="$PROJECT/lib"
TEST_PROGRAMS="$PROJECT/docker/test-programs"

# ── Flags ────────────────────────────────────────────────────────────────────
BUILD=1
RUN_MATHLIB=1
RUN_DOCKER=1       # arm64 Docker on by default
RUN_AMD64=0
QUICK=0
INNER=0            # set when this script is running INSIDE a Docker container
for arg in "$@"; do
  case "$arg" in
    --no-build)   BUILD=0 ;;
    --no-mathlib) RUN_MATHLIB=0 ;;
    --no-docker)  RUN_DOCKER=0 ;;
    --amd64)      RUN_AMD64=1 ;;
    --quick)      QUICK=1; RUN_DOCKER=0 ;;
    --inner)      INNER=1; RUN_DOCKER=0 ;;  # don't recurse when inside Docker
    --help|-h)
      grep '^#' "$0" | grep -v '^#!/' | sed 's/^# \{0,2\}//' | head -20
      exit 0 ;;
  esac
done

CPU_COUNT=$(sysctl -n hw.logicalcpu 2>/dev/null || nproc 2>/dev/null || echo 4)

# ── Helpers ──────────────────────────────────────────────────────────────────
PASS_COUNT=0
FAIL_COUNT=0
FAIL_LIST=()
SKIP_LIST=()
START_TIME=$SECONDS

pass() { echo "  ✓ $1"; PASS_COUNT=$((PASS_COUNT+1)); }
fail() { echo "  ✗ $1"; FAIL_COUNT=$((FAIL_COUNT+1)); FAIL_LIST+=("$1"); }
skip() { echo "  - $1 (skipped: $2)"; SKIP_LIST+=("$1"); }

section() {
  echo ""
  echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  printf "  %s\n" "$1"
  echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
}

TMPDIR_BASE="$(mktemp -d)"
TMPDIR="$TMPDIR_BASE/work"
mkdir -p "$TMPDIR"
trap 'rm -rf "$TMPDIR_BASE"' EXIT

# ═══════════════════════════════════════════════════════════════════════════════
# LOCAL TESTS (Mac host, or inside Docker with --inner)
# ═══════════════════════════════════════════════════════════════════════════════

# ── 1. Build ──────────────────────────────────────────────────────────────────
section "1. Build  [$(uname -sm)]"
if [[ $BUILD -eq 1 && $INNER -eq 0 ]]; then
  echo "  cmake --build $BUILD_DIR -j$CPU_COUNT"
  if cmake --build "$BUILD_DIR" \
       --target firstc fir test_compiler \
       -j"$CPU_COUNT" \
       2>"$TMPDIR/build_err" >/dev/null; then
    pass "compiler built from source"
  else
    fail "build FAILED — aborting"
    tail -20 "$TMPDIR/build_err"
    exit 1
  fi
elif [[ $BUILD -eq 1 && $INNER -eq 1 ]]; then
  echo "  --inner: binary already built at $FIRSTC"
fi

[[ -x "$FIRSTC" ]] || { fail "firstc not found at $FIRSTC"; exit 1; }
[[ -x "$FIR_BIN" ]] || { fail "fir not found at $FIR_BIN"; exit 1; }
VERSION=$("$FIRSTC" --version 2>&1 | head -1)
echo "  $FIRSTC → $VERSION"
pass "firstc + fir present"

# ── 2. Unit tests ─────────────────────────────────────────────────────────────
section "2. Unit tests (ctest)"
if ctest --test-dir "$BUILD_DIR" \
     -j"$CPU_COUNT" \
     --output-on-failure -Q \
     2>"$TMPDIR/ctest_err" >/dev/null; then
  COUNT=$(ctest --test-dir "$BUILD_DIR" -N 2>/dev/null | grep "Total Tests:" | awk '{print $NF}')
  pass "ctest: all ${COUNT:-?} suites passed"
else
  fail "ctest: some unit tests failed — see $BUILD_DIR/Testing/Temporary/LastTest.log"
  tail -5 "$TMPDIR/ctest_err"
fi

if [[ $QUICK -eq 1 ]]; then
  echo ""
  echo "  (--quick: running feature tests then stopping)"
  # (the feature tests and summary below handle the rest)
fi

# ── 3. Feature regression tests ───────────────────────────────────────────────
section "3. Feature regression tests"

echo "  [3a] Core runtime programs (01-07, 10)"
for src in "$TEST_PROGRAMS"/0[1-7]_*.first "$TEST_PROGRAMS"/10_*.first; do
  [[ -e "$src" ]] || continue
  name="$(basename "$src" .first)"
  out="$TMPDIR/$name"
  if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" 2>"$TMPDIR/err"; then
    if "$out" >/dev/null 2>&1; then pass "$name"
    else fail "$name (run failed: $("$out" 2>&1 | head -1))"; fi
  else
    fail "$name (compile): $(head -1 "$TMPDIR/err")"
  fi
done

echo "  [3b] FFI programs (08 --link-obj C, 09 --link-lib sqlite3)"
FFI_DIR="$TMPDIR/ffi"; mkdir -p "$FFI_DIR"
# 08: C object FFI
if [[ -f "$TEST_PROGRAMS/08_ffi_add.c" ]]; then
  if cc -c "$TEST_PROGRAMS/08_ffi_add.c" -o "$FFI_DIR/c_ffi_add.o" 2>"$TMPDIR/err"; then
    out="$FFI_DIR/ffi_add"
    if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$TEST_PROGRAMS/08_ffi_add.first" \
         --link-obj "$FFI_DIR/c_ffi_add.o" -o "$out" 2>"$TMPDIR/err"; then
      if "$out" >/dev/null 2>&1; then pass "08_ffi_add (--link-obj)"
      else fail "08_ffi_add (run failed)"; fi
    else fail "08_ffi_add (compile): $(head -1 "$TMPDIR/err")"; fi
  else fail "08_ffi_add (cc): $(head -1 "$TMPDIR/err")"; fi
fi
# 09: sqlite FFI (needs sqlite3.h header)
if [[ -f "$TEST_PROGRAMS/09_sqlite_wrap.c" ]]; then
  SDK_INC="$(xcrun --show-sdk-path 2>/dev/null)/usr/include"
  if [[ -f "/usr/include/sqlite3.h" || -f "/usr/local/include/sqlite3.h" || \
        -f "$SDK_INC/sqlite3.h" ]] || pkg-config --exists sqlite3 2>/dev/null; then
    SQ_FLAGS="$(pkg-config --cflags sqlite3 2>/dev/null || true)"
    if cc -c $SQ_FLAGS "$TEST_PROGRAMS/09_sqlite_wrap.c" -o "$FFI_DIR/sqlite_wrap.o" 2>"$TMPDIR/err"; then
      out="$FFI_DIR/sqlite_test"
      if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$TEST_PROGRAMS/09_sqlite.first" \
           --link-obj "$FFI_DIR/sqlite_wrap.o" --link-lib sqlite3 -o "$out" 2>"$TMPDIR/err"; then
        if "$out" >/dev/null 2>&1; then pass "09_sqlite (--link-lib)"
        else fail "09_sqlite (run failed)"; fi
      else fail "09_sqlite (compile): $(head -1 "$TMPDIR/err")"; fi
    else fail "09_sqlite (cc): $(head -1 "$TMPDIR/err")"; fi
  else
    skip "09_sqlite" "sqlite3.h not found (install libsqlite3-dev)"
  fi
fi

echo "  [3c] New feature: if without parens / then-else form"
src="$TEST_PROGRAMS/11_if_no_paren.first"
out="$TMPDIR/11_if_no_paren"
if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" 2>"$TMPDIR/err"; then
  RESULT=$("$out" 2>&1)
  NP=$(echo "$RESULT" | grep -c "^PASS:" || true)
  NF=$(echo "$RESULT" | grep -c "^FAIL:" || true)
  if [[ $NF -eq 0 && $NP -gt 0 ]]; then pass "if-no-paren: $NP checks"
  else fail "if-no-paren: $NF failures — $RESULT"; fi
else
  fail "if-no-paren: compile error — $(head -1 "$TMPDIR/err")"
fi

echo "  [3d] New feature: multi-constraint generics [A][B]"
src="$TEST_PROGRAMS/12_multi_constraint.first"
out="$TMPDIR/12_multi_constraint"
if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" 2>"$TMPDIR/err"; then
  if "$out" 2>&1 | grep -q "PASS:"; then pass "multi-constraint axiom/theorem"
  else fail "multi-constraint: no PASS output"; fi
else
  fail "multi-constraint: compile error — $(head -1 "$TMPDIR/err")"
fi

if [[ $QUICK -eq 1 ]]; then
  ELAPSED=$((SECONDS - START_TIME))
  echo ""
  echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  printf "  Results: %d passed, %d failed  (%ds)\n" "$PASS_COUNT" "$FAIL_COUNT" "$ELAPSED"
  echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  if [[ ${#FAIL_LIST[@]} -gt 0 ]]; then
    for f in "${FAIL_LIST[@]}"; do echo "    ✗ $f"; done
    exit 1
  fi
  echo "  All checks passed."; exit 0
fi

# ── 4. first-examples ─────────────────────────────────────────────────────────
section "4. first-examples"
if [[ ! -d "$FIRST_EXAMPLES" ]]; then
  skip "first-examples" "not found at $FIRST_EXAMPLES"
else
  for category in applications theorems; do
    echo "  [$category]"
    for dir in "$FIRST_EXAMPLES/$category"/*/; do
      [[ -d "$dir" ]] || continue
      name="$(basename "$dir")"
      out="$TMPDIR/ex_${category}_${name}"
      if (cd "$dir" && env \
            PATH="$BUILD_DIR/bin:$PATH" \
            FIRST_LIB_PATH="$LIB_DIR" \
            "$FIR_BIN" build -o "$out" 2>"$TMPDIR/err" >/dev/null); then
        pass "$category/$name"
      else
        fail "$category/$name: $(head -2 "$TMPDIR/err" | tr '\n' ' ')"
      fi
    done
  done
fi

# ── 5. first-packages ─────────────────────────────────────────────────────────
section "5. first-packages"
if [[ ! -d "$PACKAGES_TESTS" ]]; then
  skip "first-packages" "packages-tests not found at $PACKAGES_TESTS"
else
  for dir in "$PACKAGES_TESTS"/test-*/; do
    [[ -d "$dir" ]] || continue
    pkg="$(basename "$dir")"
    out=$(cd "$dir" && env \
            PATH="$BUILD_DIR/bin:$PATH" \
            FIRST_LIB_PATH="$LIB_DIR" \
            "$FIR_BIN" run 2>&1) || true
    if echo "$out" | grep -q "PASS:"; then
      pass "$pkg"
    else
      fail "$pkg: $(echo "$out" | grep -v '^Build\|^Built\|^Building' | head -2 | tr '\n' '|')"
    fi
  done
fi

# ── 6. first-mathlib ──────────────────────────────────────────────────────────
if [[ $RUN_MATHLIB -eq 1 ]]; then
  section "6. first-mathlib modules"
  if [[ ! -d "$FIRST_MATHLIB" ]]; then
    skip "first-mathlib" "not found at $FIRST_MATHLIB"
  else
    for mod in \
      Logic/Basic Nat/Basic Int/Basic Real/Basic Rat/Basic \
      NumberTheory/Basic Algebra/Ring Algebra/Group Algebra/Field \
      Algebra/Module Order/Basic List/Basic Combinatorics/Basic; do
      src="$FIRST_MATHLIB/$mod.first"
      [[ -f "$src" ]] || { skip "$mod" "source not found"; continue; }
      out="$TMPDIR/ml_$(echo "$mod" | tr '/' '_').o"   # .o = object only, no link
      if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" \
           --lib-path "$FIRST_MATHLIB" \
           --lib-path "$LIB_DIR" \
           -o "$out" 2>"$TMPDIR/err"; then
        pass "$mod"
      else
        # Library modules have no main() — linker-only failure is expected/OK
        NLINK=$(grep -c "Linking failed\|_main.*referenced\|linker command failed" "$TMPDIR/err" 2>/dev/null || true)
        NERR=$(grep "^error" "$TMPDIR/err" | grep -vc "Linking failed" || true)
        if [[ $NERR -eq 0 && $NLINK -gt 0 ]]; then
          pass "$mod (type-check OK)"
        else
          fail "$mod ($NERR errors): $(grep "^error" "$TMPDIR/err" | grep -v "Linking failed" | head -1)"
        fi
      fi
    done
  fi
fi

# ═══════════════════════════════════════════════════════════════════════════════
# DOCKER TESTS  (only on host — INNER runs skip this block)
# ═══════════════════════════════════════════════════════════════════════════════
_docker_platform() {
  local arch="$1"          # arm64 | x86_64
  local build_img="$2"     # first-linux-build-arm64:latest
  local test_img="$3"      # first-linux-test:latest
  local build_dir="$4"     # build-linux-arm64

  section "Docker [$arch]"

  if ! command -v docker &>/dev/null || ! docker info &>/dev/null 2>&1; then
    skip "Docker $arch" "Docker not running"
    return
  fi
  if ! docker image inspect "$build_img" &>/dev/null; then
    skip "Docker $arch" "image $build_img not found"
    return
  fi
  if ! docker image inspect "$test_img" &>/dev/null; then
    skip "Docker $arch" "image $test_img not found"
    return
  fi

  local abs_build_dir="$PROJECT/$build_dir"
  local build_log="$TMPDIR/docker_${arch}_build.log"
  local test_log="$TMPDIR/docker_${arch}_test.log"

  # ── Step 1: Build Linux binary ──────────────────────────────────────────────
  echo "  Building Linux $arch binary (output → $build_dir/)..."
  if docker run --rm \
       -v "$PROJECT:$PROJECT" \
       -w "$PROJECT" \
       "$build_img" \
       bash -c "
         set -e
         mkdir -p '$abs_build_dir'
         cd '$abs_build_dir'
         cmake '$PROJECT' \
           -DCMAKE_BUILD_TYPE=Release \
           -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
           -DFIRST_USE_GC=OFF \
           -DBUILD_TESTS=ON \
           -DBUILD_EXAMPLES=OFF \
           -DBUILD_RUNTIME_TESTS=OFF \
           -DCMAKE_INSTALL_PREFIX=/usr/local \
           -Wno-dev \
           -DCMAKE_VERBOSE_MAKEFILE=OFF \
           2>&1 | tail -3
         make -j\$(nproc) firstc fir test_compiler 2>&1 | tail -5
         echo BUILD_DONE
       " 2>&1 | tee "$build_log" | tail -3
  then
    if grep -q "BUILD_DONE" "$build_log"; then
      pass "Docker $arch: build"
    else
      fail "Docker $arch: build did not complete"
      return
    fi
  else
    fail "Docker $arch: docker build run failed"
    return
  fi

  # ── Step 2: Run full test suite inside the test image ───────────────────────
  echo "  Running full test suite in Docker $arch..."
  local mounts=()
  mounts+=(-v "$PROJECT:$PROJECT")
  [[ -d "$PACKAGES_TESTS" ]] && mounts+=(-v "$PACKAGES_TESTS:$PACKAGES_TESTS")
  [[ -d "$FIRST_EXAMPLES"  ]] && mounts+=(-v "$FIRST_EXAMPLES:$FIRST_EXAMPLES")
  [[ -d "$FIRST_MATHLIB"   ]] && mounts+=(-v "$FIRST_MATHLIB:$FIRST_MATHLIB")
  [[ -d "$FIRST_PACKAGES"  ]] && mounts+=(-v "$FIRST_PACKAGES:$FIRST_PACKAGES")

  local mathlib_flag="--mathlib"
  [[ $RUN_MATHLIB -eq 0 ]] && mathlib_flag="--no-mathlib"

  if docker run --rm \
       "${mounts[@]}" \
       -w "$PROJECT" \
       -e "BUILD_DIR=$abs_build_dir" \
       -e "PACKAGES_TESTS=$PACKAGES_TESTS" \
       -e "FIRST_EXAMPLES=$FIRST_EXAMPLES" \
       -e "FIRST_MATHLIB=$FIRST_MATHLIB" \
       -e "FIRST_PACKAGES=$FIRST_PACKAGES" \
       "$test_img" \
       bash "$PROJECT/scripts/test-local.sh" --no-build "$mathlib_flag" --inner \
       2>&1 | tee "$test_log"
  then
    local dp=$(grep -c "✓" "$test_log" || true)
    local df=$(grep -c "✗" "$test_log" || true)
    if [[ $df -eq 0 ]]; then
      pass "Docker $arch: all $dp tests passed"
    else
      fail "Docker $arch: $df failures (see above)"
      # failures already printed to tty via tee
    fi
  else
    fail "Docker $arch: test container exited non-zero"
  fi
}

if [[ $RUN_DOCKER -eq 1 && $INNER -eq 0 ]]; then
  _docker_platform arm64   "first-linux-build-arm64:latest" "first-linux-test:latest"      "build-linux-arm64"
fi
if [[ $RUN_AMD64 -eq 1 && $INNER -eq 0 ]]; then
  _docker_platform x86_64  "first-linux-build-x86_64:latest" "first-linux-test-amd64:latest" "build-linux-x86_64"
fi

# ═══════════════════════════════════════════════════════════════════════════════
# Summary
# ═══════════════════════════════════════════════════════════════════════════════
ELAPSED=$((SECONDS - START_TIME))
echo ""
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
printf "  Results: %d passed, %d failed" "$PASS_COUNT" "$FAIL_COUNT"
[[ ${#SKIP_LIST[@]} -gt 0 ]] && printf ", %d skipped" "${#SKIP_LIST[@]}"
printf "  (%ds)\n" "$ELAPSED"
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

if [[ ${#FAIL_LIST[@]} -gt 0 ]]; then
  echo ""
  echo "  Failures:"
  for f in "${FAIL_LIST[@]}"; do echo "    ✗ $f"; done
  echo ""
  exit 1
fi

echo "  All checks passed."
echo ""
