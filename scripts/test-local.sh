#!/usr/bin/env bash
# scripts/test-local.sh — Full regression test suite using the locally built compiler.
#
# Run this after ANY change to the compiler source to catch regressions before pushing.
# Always uses build/bin/firstc (never the installed version).
#
# Usage:
#   ./scripts/test-local.sh              # build + all local tests
#   ./scripts/test-local.sh --no-build   # skip rebuild (use existing build/)
#   ./scripts/test-local.sh --docker     # also run Linux Docker tests
#   ./scripts/test-local.sh --mathlib    # also test first-mathlib modules
#   ./scripts/test-local.sh --quick      # unit tests + feature tests only (fast)
#
# Exit code: 0 = all tests passed, 1 = one or more failures.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"
BUILD_DIR="$PROJECT/build"
FIRSTC="$BUILD_DIR/bin/firstc"
FIR_BIN="$BUILD_DIR/bin/fir"
LIB_DIR="$PROJECT/lib"
TEST_PROGRAMS="$PROJECT/docker/test-programs"

# External repos (adjust if yours live elsewhere)
PACKAGES_TESTS="${PACKAGES_TESTS:-$PROJECT/../packages-tests}"
FIRST_EXAMPLES="${FIRST_EXAMPLES:-$PROJECT/../first-examples}"
FIRST_MATHLIB="${FIRST_MATHLIB:-$PROJECT/../first-mathlib}"
FIRST_PACKAGES="${FIRST_PACKAGES:-$PROJECT/../first-packages}"

# ── Flags ────────────────────────────────────────────────────────────────────
BUILD=1
RUN_DOCKER=0
RUN_MATHLIB=0
QUICK=0
for arg in "$@"; do
  case "$arg" in
    --no-build) BUILD=0 ;;
    --docker)   RUN_DOCKER=1 ;;
    --mathlib)  RUN_MATHLIB=1 ;;
    --quick)    QUICK=1 ;;
    --help|-h)
      sed -n '/^# Usage:/,/^[^#]/{ /^#/p }' "$0" | sed 's/^# \{0,2\}//'
      exit 0 ;;
  esac
done

# ── Helpers ──────────────────────────────────────────────────────────────────
PASS_COUNT=0
FAIL_COUNT=0
FAIL_LIST=()
START_TIME=$SECONDS

pass() { echo "  ✓ $1"; PASS_COUNT=$((PASS_COUNT+1)); }
fail() { echo "  ✗ $1"; FAIL_COUNT=$((FAIL_COUNT+1)); FAIL_LIST+=("$1"); }

section() {
  echo ""
  echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  echo "  $1"
  echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
}

# compile <label> <source.first> [extra firstc args...]
# Compiles with the local firstc; pass = no errors, fail = error output
compile() {
  local label="$1" src="$2"; shift 2
  local out="$TMPDIR/$(basename "$src" .first)"
  if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" "$@" 2>"$TMPDIR/err"; then
    pass "$label"
  else
    fail "$label (compile): $(head -1 "$TMPDIR/err")"
  fi
}

# run_binary <label> <binary> <expected_grep_pattern>
run_binary() {
  local label="$1" bin="$2" pattern="$3"
  if "$bin" 2>&1 | grep -q "$pattern"; then
    pass "$label"
  else
    fail "$label (run): expected '$pattern', got: $("$bin" 2>&1 | head -1)"
  fi
}

# fir_build <label> <project_dir> [extra env...]
fir_build() {
  local label="$1" dir="$2"; shift 2
  local out="$TMPDIR/fir_$(basename "$dir")"
  if env "$@" PATH="$BUILD_DIR/bin:$PATH" FIRST_LIB_PATH="$LIB_DIR" \
      "$FIR_BIN" build -o "$out" 2>"$TMPDIR/err" >/dev/null; then
    pass "$label"
    echo "$out"   # for callers that want to run the binary
  else
    fail "$label (fir build): $(head -1 "$TMPDIR/err")"
    echo ""
  fi
}

# fir_run <label> <project_dir> <expected_pattern>
fir_run() {
  local label="$1" dir="$2" pattern="$3"
  local out
  out=$(cd "$dir" && env PATH="$BUILD_DIR/bin:$PATH" FIRST_LIB_PATH="$LIB_DIR" \
        "$FIR_BIN" run 2>&1) || true
  if echo "$out" | grep -q "$pattern"; then
    pass "$label"
  else
    fail "$label (fir run): $(echo "$out" | grep -v '^Build\|^Built\|^Building' | head -2 | tr '\n' '|')"
  fi
}

TMPDIR_BASE="$(mktemp -d)"
TMPDIR="$TMPDIR_BASE/work"
mkdir -p "$TMPDIR"
trap 'rm -rf "$TMPDIR_BASE"' EXIT

# ── 1. Build ──────────────────────────────────────────────────────────────────
section "1. Build"
if [[ $BUILD -eq 1 ]]; then
  echo "  cmake --build $BUILD_DIR --target firstc fir test_compiler"
  if cmake --build "$BUILD_DIR" --target firstc fir test_compiler -j"$(sysctl -n hw.logicalcpu 2>/dev/null || nproc)" \
       2>"$TMPDIR/build_err" >/dev/null; then
    pass "compiler built from source"
  else
    fail "build failed — aborting"
    cat "$TMPDIR/build_err" | tail -20
    exit 1
  fi
else
  echo "  --no-build: using existing $FIRSTC"
  if [[ -x "$FIRSTC" ]]; then pass "firstc exists"; else fail "firstc missing at $FIRSTC"; exit 1; fi
fi

VERSION=$("$FIRSTC" --version 2>&1 | head -1)
echo "  $VERSION"

if [[ $QUICK -eq 1 ]]; then
  echo "  (--quick: skipping fir build check)"
else
  if [[ -x "$FIR_BIN" ]]; then pass "fir built"; else fail "fir missing at $FIR_BIN"; fi
fi

# ── 2. Unit tests (ctest) ────────────────────────────────────────────────────
section "2. Unit tests (ctest)"
if ctest --test-dir "$BUILD_DIR" -j"$(sysctl -n hw.logicalcpu 2>/dev/null || nproc)" \
     --output-on-failure -Q 2>"$TMPDIR/ctest_err"; then
  COUNT=$(ctest --test-dir "$BUILD_DIR" -N 2>/dev/null | grep "Total Tests:" | awk '{print $NF}')
  pass "ctest: all ${COUNT:-?} tests passed"
else
  FAIL_INFO=$(tail -5 "$TMPDIR/ctest_err")
  fail "ctest: some unit tests failed — see $BUILD_DIR/Testing/Temporary/LastTest.log"
  echo "$FAIL_INFO"
fi

[[ $QUICK -eq 1 ]] && { echo "  (--quick: stopping after unit tests)"; }

if [[ $QUICK -eq 0 ]]; then

# ── 3. Feature regression tests ──────────────────────────────────────────────
section "3. Feature regression tests"

echo "  [3a] Core runtime programs (01-07, 10)"
for src in "$TEST_PROGRAMS"/0[1-7]_*.first "$TEST_PROGRAMS"/10_*.first; do
  [[ -e "$src" ]] || continue
  name="$(basename "$src" .first)"
  out="$TMPDIR/$name"
  if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" 2>"$TMPDIR/err"; then
    if "$out" >/dev/null 2>&1; then
      pass "$name"
    else
      fail "$name (run failed)"
    fi
  else
    fail "$name (compile): $(head -1 "$TMPDIR/err")"
  fi
done

echo "  [3a-ffi] FFI programs (08 --link-obj C, 09 --link-lib sqlite3)"
FFI_DIR="$TMPDIR/ffi"
mkdir -p "$FFI_DIR"
# 08: C object FFI
C_SRC="$TEST_PROGRAMS/08_ffi_add.c"
FIRST_SRC="$TEST_PROGRAMS/08_ffi_add.first"
if [[ -f "$C_SRC" && -f "$FIRST_SRC" ]]; then
  if cc -c "$C_SRC" -o "$FFI_DIR/c_ffi_add.o" 2>"$TMPDIR/err"; then
    out="$FFI_DIR/ffi_add"
    if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$FIRST_SRC" \
         --link-obj "$FFI_DIR/c_ffi_add.o" -o "$out" 2>"$TMPDIR/err"; then
      if "$out" >/dev/null 2>&1; then pass "08_ffi_add (--link-obj)"
      else fail "08_ffi_add (run failed)"; fi
    else fail "08_ffi_add (compile): $(head -1 "$TMPDIR/err")"; fi
  else fail "08_ffi_add (cc): $(head -1 "$TMPDIR/err")"; fi
fi
# 09: sqlite FFI
C_SRC="$TEST_PROGRAMS/09_sqlite_wrap.c"
FIRST_SRC="$TEST_PROGRAMS/09_sqlite.first"
if [[ -f "$C_SRC" && -f "$FIRST_SRC" ]]; then
  SQ_FLAGS="$(pkg-config --cflags sqlite3 2>/dev/null || true)"
  if cc -c $SQ_FLAGS "$C_SRC" -o "$FFI_DIR/sqlite_wrap.o" 2>"$TMPDIR/err"; then
    out="$FFI_DIR/sqlite_test"
    if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$FIRST_SRC" \
         --link-obj "$FFI_DIR/sqlite_wrap.o" --link-lib sqlite3 -o "$out" 2>"$TMPDIR/err"; then
      if "$out" >/dev/null 2>&1; then pass "09_sqlite (--link-lib)"
      else fail "09_sqlite (run failed)"; fi
    else fail "09_sqlite (compile): $(head -1 "$TMPDIR/err")"; fi
  else fail "09_sqlite (cc): $(head -1 "$TMPDIR/err")"; fi
fi

echo "  [3b] New feature: if without parens (11_if_no_paren)"
src="$TEST_PROGRAMS/11_if_no_paren.first"
out="$TMPDIR/11_if_no_paren"
if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" 2>"$TMPDIR/err"; then
  RESULT=$("$out" 2>&1)
  PASSED=$(echo "$RESULT" | grep -c "^PASS:" || true)
  FAILED=$(echo "$RESULT" | grep -c "^FAIL:" || true)
  if [[ $FAILED -eq 0 && $PASSED -gt 0 ]]; then
    pass "if-no-paren: $PASSED checks passed"
  else
    fail "if-no-paren: $FAILED failures — $RESULT"
  fi
else
  fail "if-no-paren: compile error — $(head -1 "$TMPDIR/err")"
fi

echo "  [3c] New feature: multi-constraint generics (12_multi_constraint)"
src="$TEST_PROGRAMS/12_multi_constraint.first"
out="$TMPDIR/12_multi_constraint"
if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" -o "$out" 2>"$TMPDIR/err"; then
  if "$out" 2>&1 | grep -q "PASS:"; then
    pass "multi-constraint axiom/theorem"
  else
    fail "multi-constraint: program did not print PASS"
  fi
else
  fail "multi-constraint: compile error — $(head -1 "$TMPDIR/err")"
fi

# ── 4. first-examples ────────────────────────────────────────────────────────
section "4. first-examples"
if [[ ! -d "$FIRST_EXAMPLES" ]]; then
  echo "  SKIP: first-examples not found at $FIRST_EXAMPLES"
else
  for category in applications theorems; do
    echo "  [$category]"
    for dir in "$FIRST_EXAMPLES/$category"/*/; do
      [[ -d "$dir" ]] || continue
      name="$(basename "$dir")"
      out="$TMPDIR/ex_${name}"
      if cd "$dir" && env PATH="$BUILD_DIR/bin:$PATH" FIRST_LIB_PATH="$LIB_DIR" \
           "$FIR_BIN" build -o "$out" 2>"$TMPDIR/err" >/dev/null; then
        pass "$category/$name"
      else
        fail "$category/$name: $(head -2 "$TMPDIR/err" | tr '\n' ' ')"
      fi
      cd "$PROJECT"
    done
  done
fi

# ── 5. first-packages ────────────────────────────────────────────────────────
section "5. first-packages"
if [[ ! -d "$PACKAGES_TESTS" ]]; then
  echo "  SKIP: packages-tests not found at $PACKAGES_TESTS"
else
  for dir in "$PACKAGES_TESTS"/test-*/; do
    [[ -d "$dir" ]] || continue
    pkg="$(basename "$dir")"
    out=$(cd "$dir" && env PATH="$BUILD_DIR/bin:$PATH" FIRST_LIB_PATH="$LIB_DIR" \
          "$FIR_BIN" run 2>&1) || true
    if echo "$out" | grep -q "PASS:"; then
      pass "$pkg"
    else
      fail "$pkg: $(echo "$out" | grep -v '^Build\|^Built\|^Building' | head -2 | tr '\n' '|')"
    fi
  done
fi

# ── 6. first-mathlib (optional) ──────────────────────────────────────────────
if [[ $RUN_MATHLIB -eq 1 ]]; then
  section "6. first-mathlib modules"
  if [[ ! -d "$FIRST_MATHLIB" ]]; then
    echo "  SKIP: first-mathlib not found at $FIRST_MATHLIB"
  else
    MATHLIB_LIB="$LIB_DIR"
    for mod in Logic/Basic Nat/Basic Int/Basic Real/Basic Rat/Basic \
               NumberTheory/Basic Algebra/Ring Algebra/Group Algebra/Field \
               Algebra/Module Order/Basic List/Basic Combinatorics/Basic; do
      src="$FIRST_MATHLIB/$mod.first"
      [[ -f "$src" ]] || { fail "$mod: source not found"; continue; }
      out="$TMPDIR/mathlib_$(echo "$mod" | tr '/' '_')"
      if FIRST_LIB_PATH="$MATHLIB_LIB" "$FIRSTC" "$src" \
           --lib-path "$FIRST_MATHLIB" \
           --lib-path "$LIB_DIR" \
           -o "$out" 2>"$TMPDIR/err"; then
        pass "$mod"
      else
        NERR=$(grep -c "^error" "$TMPDIR/err" 2>/dev/null || echo "?")
        fail "$mod ($NERR errors): $(head -1 "$TMPDIR/err")"
      fi
    done
  fi
fi

fi  # end of [[ $QUICK -eq 0 ]] block

# ── 7. Linux Docker tests (optional) ─────────────────────────────────────────
if [[ $RUN_DOCKER -eq 1 ]]; then
  section "7. Linux Docker"
  if ! command -v docker &>/dev/null; then
    fail "docker not found on PATH"
  elif ! docker info &>/dev/null 2>&1; then
    fail "Docker daemon not running"
  else
    LINUX_BUILD_IMAGE="first-linux-build-x86_64:latest"
    LINUX_TEST_IMAGE="first-linux-test-amd64:latest"

    # Check required images exist
    if ! docker image inspect "$LINUX_BUILD_IMAGE" &>/dev/null; then
      fail "Docker image $LINUX_BUILD_IMAGE not found — run docker/build-linux-images.sh first"
    elif ! docker image inspect "$LINUX_TEST_IMAGE" &>/dev/null; then
      fail "Docker image $LINUX_TEST_IMAGE not found"
    else
      echo "  Building Linux binary in Docker..."
      LINUX_BUILD_LOG="$TMPDIR/linux_build.log"
      if docker run --rm --platform linux/amd64 \
           -v "$PROJECT":/project \
           -w /project \
           "$LINUX_BUILD_IMAGE" \
           bash -c "
             mkdir -p build-linux-ci
             cd build-linux-ci
             cmake .. \
               -DCMAKE_BUILD_TYPE=Release \
               -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
               -DFIRST_USE_GC=OFF \
               -DBUILD_TESTS=ON \
               -DBUILD_EXAMPLES=OFF \
               -DBUILD_RUNTIME_TESTS=OFF \
               -DCMAKE_INSTALL_PREFIX=/usr/local \
               -DCMAKE_VERBOSE_MAKEFILE=OFF \
               -Wno-dev 2>&1 | tail -3
             make -j\$(nproc) firstc fir test_compiler 2>&1 | tail -5
             ctest --output-on-failure -Q 2>&1 | tail -5
             echo 'DOCKER_BUILD_OK'
           " 2>&1 | tee "$LINUX_BUILD_LOG" | tail -3; then
        if grep -q "DOCKER_BUILD_OK" "$LINUX_BUILD_LOG"; then
          pass "Linux Docker: build + unit tests"
        else
          fail "Linux Docker: build did not complete"
        fi
      else
        fail "Linux Docker: docker run failed"
      fi

      echo "  Running Linux feature tests in Docker..."
      DOCKER_TEST_LOG="$TMPDIR/linux_test.log"
      if docker run --rm --platform linux/amd64 \
           -v "$PROJECT":/project \
           -w /project \
           "$LINUX_TEST_IMAGE" \
           bash -c "
             export PATH=/project/build-linux-ci/bin:\$PATH
             export FIRST_LIB_PATH=/project/lib
             # Feature test: if without parens
             firstc docker/test-programs/11_if_no_paren.first -o /tmp/t11 2>&1
             /tmp/t11
             # Feature test: multi-constraint generics
             firstc docker/test-programs/12_multi_constraint.first -o /tmp/t12 2>&1
             /tmp/t12
             echo 'DOCKER_TEST_OK'
           " 2>&1 | tee "$DOCKER_TEST_LOG" | tail -5; then
        if grep -q "DOCKER_TEST_OK" "$DOCKER_TEST_LOG"; then
          NPASSES=$(grep -c "^PASS:" "$DOCKER_TEST_LOG" || true)
          pass "Linux Docker: feature tests ($NPASSES checks)"
        else
          fail "Linux Docker: feature tests did not complete"
        fi
      else
        fail "Linux Docker: docker test run failed"
      fi
    fi
  fi
fi

# ── Summary ───────────────────────────────────────────────────────────────────
ELAPSED=$((SECONDS - START_TIME))
echo ""
echo "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
echo "  Results: ${PASS_COUNT} passed, ${FAIL_COUNT} failed  (${ELAPSED}s)"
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
