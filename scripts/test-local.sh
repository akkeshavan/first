#!/usr/bin/env bash
# scripts/test-local.sh — Full regression suite using the locally built compiler.
#
# Run this after ANY change to the compiler source, before pushing or releasing.
# Always uses BUILD_DIR/bin/firstc (never the installed version).
#
# Usage:
#   ./scripts/test-local.sh                 # Mac + Docker Ubuntu + Docker Debian
#   ./scripts/test-local.sh --no-build      # skip cmake rebuild on Mac
#   ./scripts/test-local.sh --no-mathlib    # skip first-mathlib modules
#   ./scripts/test-local.sh --no-docker     # Mac only (skip all Docker)
#   ./scripts/test-local.sh --ubuntu-only   # Docker Ubuntu only
#   ./scripts/test-local.sh --debian-only   # Docker Debian only
#   ./scripts/test-local.sh --build-images  # rebuild Docker CI images before testing
#   ./scripts/test-local.sh --quick         # unit + feature tests only (~2s), no Docker
#
# Docker runs build the compiler FROM SOURCE inside each container, then run all
# 5 test suites — this catches build breakage before it hits CI.
# CI images: docker/Dockerfile.ci-ubuntu (Ubuntu 22.04) and docker/Dockerfile.ci-debian (Debian 12)
#
# Environment overrides:
#   BUILD_DIR        path to build directory (default: $PROJECT/build)
#   PACKAGES_TESTS   path to packages-tests repo
#   FIRST_EXAMPLES   path to first-examples repo
#   FIRST_MATHLIB    path to first-mathlib repo
#   FIRST_PACKAGES   path to first-packages repo
#   FIRST_BOOK       path to first-book repo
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
FIRST_BOOK="${FIRST_BOOK:-$PROJECT/../first-book}"
# Resolve to absolute paths
PACKAGES_TESTS="$(cd "$PACKAGES_TESTS" 2>/dev/null && pwd || echo "$PACKAGES_TESTS")"
FIRST_EXAMPLES="$(cd "$FIRST_EXAMPLES" 2>/dev/null && pwd || echo "$FIRST_EXAMPLES")"
FIRST_MATHLIB="$(cd "$FIRST_MATHLIB" 2>/dev/null && pwd || echo "$FIRST_MATHLIB")"
FIRST_PACKAGES="$(cd "$FIRST_PACKAGES" 2>/dev/null && pwd || echo "$FIRST_PACKAGES")"
FIRST_BOOK="$(cd "$FIRST_BOOK" 2>/dev/null && pwd || echo "$FIRST_BOOK")"

# ── Build directory (overridable so Docker inner runs use the Linux binary) ───
BUILD_DIR="${BUILD_DIR:-$PROJECT/build}"
FIRSTC="$BUILD_DIR/bin/firstc"
FIR_BIN="$BUILD_DIR/bin/fir"
LIB_DIR="$PROJECT/lib"
TEST_PROGRAMS="$PROJECT/docker/test-programs"

# ── Flags ────────────────────────────────────────────────────────────────────
BUILD=1
RUN_MATHLIB=1
RUN_DOCKER=1        # Docker tests on by default
RUN_UBUNTU=1        # Ubuntu CI container
RUN_DEBIAN=1        # Debian CI container
BUILD_IMAGES=0      # rebuild Docker CI images
QUICK=0
INNER=0             # set when this script runs INSIDE a Docker container
for arg in "$@"; do
  case "$arg" in
    --no-build)    BUILD=0 ;;
    --no-mathlib)  RUN_MATHLIB=0 ;;
    --no-docker)   RUN_DOCKER=0 ;;
    --ubuntu-only) RUN_DEBIAN=0 ;;
    --debian-only) RUN_UBUNTU=0 ;;
    --build-images) BUILD_IMAGES=1 ;;
    --quick)       QUICK=1; RUN_DOCKER=0 ;;
    --inner)       INNER=1; RUN_DOCKER=0 ;;  # don't recurse when inside Docker
    # legacy flags kept for backwards compat
    --amd64)       ;;  # no-op; amd64 not supported in new distro model
    --help|-h)
      grep '^#' "$0" | grep -v '^#!/' | sed 's/^# \{0,2\}//' | head -25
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
  SDK_INC="$(xcrun --show-sdk-path 2>/dev/null || true)/usr/include"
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

# ── 6. first-book examples ────────────────────────────────────────────────────
FIRST_BOOK="${FIRST_BOOK:-$PROJECT/../first-book}"
FIRST_BOOK="$(cd "$FIRST_BOOK" 2>/dev/null && pwd || echo "$FIRST_BOOK")"
section "6. first-book examples"
if [[ ! -d "$FIRST_BOOK/examples" ]]; then
  skip "first-book examples" "not found at $FIRST_BOOK/examples"
else
  for dir in "$FIRST_BOOK/examples"/*/; do
    [[ -d "$dir" ]] || continue
    name="$(basename "$dir")"
    bk_out="$TMPDIR/bk_$name"
    bk_err="$TMPDIR/bk_$name.err"
    # Use fir build — examples use relative imports that need cwd = project root
    if (cd "$dir" && env \
          PATH="$BUILD_DIR/bin:$PATH" \
          FIRST_LIB_PATH="$LIB_DIR" \
          "$FIR_BIN" build -o "$bk_out" 2>"$bk_err" >/dev/null); then
      pass "$name"
    else
      # Linker-only failure acceptable for library-style examples (no main)
      NLINK_BK=$(grep -c "Linking failed\|_main.*referenced\|linker command failed" "$bk_err" 2>/dev/null || true)
      NERR_BK=$(grep "^error" "$bk_err" | grep -vc "Linking failed" 2>/dev/null || true)
      if [[ $NERR_BK -eq 0 && $NLINK_BK -gt 0 ]]; then
        pass "$name (typecheck OK)"
      else
        fail "$name: $(grep "^error" "$bk_err" | grep -v "Linking failed" | head -1 | sed 's|.*\[||;s|\].*: || ')"
      fi
    fi
  done
fi

# ── 7. first-packages in-package unit tests ───────────────────────────────────
section "7. first-packages (in-package tests)"
if [[ ! -d "$FIRST_PACKAGES" ]]; then
  skip "first-packages in-package" "not found at $FIRST_PACKAGES"
else
  for pkg_dir in "$FIRST_PACKAGES"/first-*/; do
    [[ -d "$pkg_dir/tests" ]] || continue
    pkg_name="$(basename "$pkg_dir")"
    # Skip packages that require C FFI compilation (covered by packages-tests)
    if [[ -d "$pkg_dir/c" ]]; then
      skip "$pkg_name" "C FFI (covered by packages-tests)"
      continue
    fi
    extra_lib=""
    [[ "$pkg_name" == "first-check" ]] && extra_lib="--lib-path $FIRST_PACKAGES/first-rand/src"
    [[ "$pkg_name" == "first-uuid"  ]] && extra_lib="--lib-path $FIRST_PACKAGES/first-rand/src"
    for test_src in "$pkg_dir/tests"/*.first; do
      [[ -f "$test_src" ]] || continue
      t_name="$(basename "$test_src" .first)"
      t_out="$TMPDIR/pkg_${pkg_name}_${t_name}"
      t_err="$TMPDIR/pkg_${pkg_name}_${t_name}.err"
      # shellcheck disable=SC2086
      if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$test_src" \
           --lib-path "$pkg_dir/src" $extra_lib \
           -o "$t_out" 2>"$t_err" && "$t_out" >/dev/null 2>&1; then
        pass "$pkg_name/$t_name"
      else
        fail "$pkg_name/$t_name: $(head -1 "$t_err" | sed 's/^error //')"
      fi
    done
  done
fi

# ── 8. first-mathlib ──────────────────────────────────────────────────────────
if [[ $RUN_MATHLIB -eq 1 ]]; then
  section "8. first-mathlib modules"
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
#
# Each distro gets ONE container that:
#   1. Builds the compiler from source (cmake + make)
#   2. Runs the full test suite (--inner --no-build)
# This catches build breakage on each distro before it hits CI.
# ═══════════════════════════════════════════════════════════════════════════════
_docker_ensure_image() {
  local tag="$1"      # e.g. first-ci-ubuntu:latest
  local dfile="$2"    # e.g. docker/Dockerfile.ci-ubuntu

  if [[ $BUILD_IMAGES -eq 1 ]] || ! docker image inspect "$tag" &>/dev/null; then
    echo "  Building image $tag from $dfile..."
    if docker build -f "$PROJECT/$dfile" -t "$tag" "$PROJECT" \
         2>&1 | tail -3; then
      pass "image $tag built"
    else
      fail "image $tag build failed"
      return 1
    fi
  fi
}

_docker_ci_distro() {
  local distro="$1"   # ubuntu | debian
  local tag="$2"      # first-ci-ubuntu:latest
  local dfile="$3"    # docker/Dockerfile.ci-ubuntu
  local bdir="$4"     # build-ci-ubuntu  (relative to PROJECT)

  section "Docker [$distro]"

  if ! command -v docker &>/dev/null || ! docker info &>/dev/null 2>&1; then
    skip "Docker $distro" "Docker not running"
    return
  fi

  _docker_ensure_image "$tag" "$dfile" || return

  local abs_bdir="$PROJECT/$bdir"
  local run_log="$TMPDIR/docker_${distro}.log"
  local mathlib_flag="--mathlib"
  [[ $RUN_MATHLIB -eq 0 ]] && mathlib_flag="--no-mathlib"

  local mounts=(-v "$PROJECT:$PROJECT")
  [[ -d "$PACKAGES_TESTS" ]] && mounts+=(-v "$PACKAGES_TESTS:$PACKAGES_TESTS")
  [[ -d "$FIRST_EXAMPLES"  ]] && mounts+=(-v "$FIRST_EXAMPLES:$FIRST_EXAMPLES")
  [[ -d "$FIRST_MATHLIB"   ]] && mounts+=(-v "$FIRST_MATHLIB:$FIRST_MATHLIB")
  [[ -d "$FIRST_PACKAGES"  ]] && mounts+=(-v "$FIRST_PACKAGES:$FIRST_PACKAGES")
  [[ -d "$FIRST_BOOK"      ]] && mounts+=(-v "$FIRST_BOOK:$FIRST_BOOK")

  echo "  Building compiler from source + running full suite in $tag..."
  if docker run --rm \
       "${mounts[@]}" \
       -w "$PROJECT" \
       -e "PACKAGES_TESTS=$PACKAGES_TESTS" \
       -e "FIRST_EXAMPLES=$FIRST_EXAMPLES" \
       -e "FIRST_MATHLIB=$FIRST_MATHLIB" \
       -e "FIRST_PACKAGES=$FIRST_PACKAGES" \
       -e "FIRST_BOOK=$FIRST_BOOK" \
       "$tag" \
       bash -c "
         set -eo pipefail
         # ── Step 1: build ────────────────────────────────────────────────────
         # Remove any stale cmake cache from prior runs (different host/distro)
         rm -rf '$abs_bdir'
         mkdir -p '$abs_bdir' && cd '$abs_bdir'
         cmake '$PROJECT' \
           -DCMAKE_BUILD_TYPE=Release \
           -DLLVM_DIR=/usr/lib/llvm-15/lib/cmake/llvm \
           -DFIRST_USE_GC=OFF \
           -DBUILD_TESTS=ON \
           -DBUILD_EXAMPLES=OFF \
           -DBUILD_RUNTIME_TESTS=OFF \
           -DCMAKE_INSTALL_PREFIX=/usr/local \
           -Wno-dev 2>&1 | tail -3
         # Build all targets — first_runtime must be built or test programs can't link
         make -j\$(nproc) 2>&1 | tail -5
         # Install runtime lib so firstc can find it at link time (mirrors CI/homebrew install)
         install -m 644 runtime/libfirst_runtime.a /usr/local/lib/
         echo 'BUILD_OK'
         # ── Step 2: test ─────────────────────────────────────────────────────
         cd '$PROJECT'
         BUILD_DIR='$abs_bdir' bash scripts/test-local.sh \
           --no-build $mathlib_flag --inner
       " 2>&1 | tee "$run_log"
  then
    local dp=$(grep -c "✓" "$run_log" || true)
    local df=$(grep -c "✗" "$run_log" || true)
    if grep -q "BUILD_OK" "$run_log" && [[ $df -eq 0 ]]; then
      pass "Docker $distro: build + all $dp tests passed"
    elif ! grep -q "BUILD_OK" "$run_log"; then
      fail "Docker $distro: BUILD FAILED (compiler did not compile on $distro)"
    else
      fail "Docker $distro: build OK but $df test failures"
    fi
  else
    if ! grep -q "BUILD_OK" "$run_log"; then
      fail "Docker $distro: BUILD FAILED (exit non-zero before tests)"
    else
      fail "Docker $distro: test suite exited non-zero"
    fi
  fi
}

if [[ $RUN_DOCKER -eq 1 && $INNER -eq 0 ]]; then
  [[ $RUN_UBUNTU -eq 1 ]] && _docker_ci_distro ubuntu "first-ci-ubuntu:latest" \
      "docker/Dockerfile.ci-ubuntu" "build-ci-ubuntu"
  [[ $RUN_DEBIAN -eq 1 ]] && _docker_ci_distro debian "first-ci-debian:latest" \
      "docker/Dockerfile.ci-debian" "build-ci-debian"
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
