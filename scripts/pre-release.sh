#!/usr/bin/env bash
# scripts/pre-release.sh — Full pre-release gate using the locally built compiler.
#
# Run this before every release. Covers Mac + Linux/amd64 + Linux/arm64.
# Always uses BUILD_DIR/bin/firstc (never the installed version).
#
# Usage:
#   ./scripts/pre-release.sh                   # Mac + Docker Ubuntu + Docker Debian
#   ./scripts/pre-release.sh --no-build        # skip cmake rebuild on Mac
#   ./scripts/pre-release.sh --no-mathlib      # skip first-mathlib modules
#   ./scripts/pre-release.sh --no-docker       # Mac only (skip all Docker)
#   ./scripts/pre-release.sh --ubuntu-only     # Docker Ubuntu only
#   ./scripts/pre-release.sh --debian-only     # Docker Debian only
#   ./scripts/pre-release.sh --build-images    # rebuild Docker CI images before testing
#   ./scripts/pre-release.sh --quick           # unit + feature tests only (~2s), no Docker
#
# Release targets tested:
#   macOS Apple Silicon (Darwin arm64)   — sections 1-9 on host
#   Linux x86-64 (Linux-x86_64)         — sections 1-9 in Docker (Ubuntu + Debian)
#
# NOT a release target (not tested here):
#   Linux ARM64 — no Linux-arm64 dist; add Docker arm64 when that changes
#   macOS Intel — no Darwin-x86_64 dist; dropped after Rosetta support window
#   Windows     — not planned
#
# Sections:
#   1. Build               cmake --build on Mac host
#   2. Unit tests          ctest (all test_* binaries)
#   3. Feature regressions compile + run docker/test-programs (incl. FFI + SQLite)
#   4. --force-effects smoke test verify effect-row enforcement flag works
#   5. first-examples      applications/ + theorems/
#   6. first-packages      packages-tests (integration)
#   7. first-book          examples that have fir.json
#   8. first-packages      in-package unit tests
#   9. first-mathlib       15 math modules (type-check)
#  10. Docker Ubuntu 22.04 Linux/amd64 — full suite from source  [→ Linux-x86_64 dist]
#  11. Docker Debian 12    Linux/amd64 — full suite from source  [→ Linux-x86_64 dist, glibc compat]
#
# Docker runs build the compiler FROM SOURCE inside each container, then run all
# sections 1–9. This catches build breakage across distros before CI.
# CI images: docker/Dockerfile.ci-ubuntu and docker/Dockerfile.ci-debian
#
# Environment overrides:
#   BUILD_DIR        path to build directory (default: $PROJECT/build)
#   PACKAGES_TESTS   path to packages-tests repo
#   FIRST_EXAMPLES   path to first-examples repo
#   FIRST_MATHLIB    path to first-mathlib repo
#   FIRST_PACKAGES   path to first-packages repo
#   FIRST_BOOK       path to first-book repo
#
# Exit code: 0 = all checks passed, 1 = one or more failures.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"

# ── External repo paths (override via env) ────────────────────────────────────
PACKAGES_TESTS="${PACKAGES_TESTS:-$PROJECT/../packages-tests}"
FIRST_EXAMPLES="${FIRST_EXAMPLES:-$PROJECT/../first-examples}"
FIRST_MATHLIB="${FIRST_MATHLIB:-$PROJECT/../first-mathlib}"
FIRST_PACKAGES="${FIRST_PACKAGES:-$PROJECT/../first-packages}"
FIRST_BOOK="${FIRST_BOOK:-$PROJECT/../first-book}"
PACKAGES_TESTS="$(cd "$PACKAGES_TESTS" 2>/dev/null && pwd || echo "$PACKAGES_TESTS")"
FIRST_EXAMPLES="$(cd "$FIRST_EXAMPLES" 2>/dev/null && pwd || echo "$FIRST_EXAMPLES")"
FIRST_MATHLIB="$(cd "$FIRST_MATHLIB" 2>/dev/null && pwd || echo "$FIRST_MATHLIB")"
FIRST_PACKAGES="$(cd "$FIRST_PACKAGES" 2>/dev/null && pwd || echo "$FIRST_PACKAGES")"
FIRST_BOOK="$(cd "$FIRST_BOOK" 2>/dev/null && pwd || echo "$FIRST_BOOK")"

# ── Build directory ───────────────────────────────────────────────────────────
BUILD_DIR="${BUILD_DIR:-$PROJECT/build}"
FIRSTC="$BUILD_DIR/bin/firstc"
FIR_BIN="$BUILD_DIR/bin/fir"
LIB_DIR="$PROJECT/lib"
TEST_PROGRAMS="$PROJECT/docker/test-programs"

# ── Flags ────────────────────────────────────────────────────────────────────
BUILD=1
RUN_MATHLIB=1
RUN_DOCKER=1
RUN_UBUNTU=1
RUN_DEBIAN=1
BUILD_IMAGES=0
QUICK=0
INNER=0
for arg in "$@"; do
  case "$arg" in
    --no-build)     BUILD=0 ;;
    --no-mathlib)   RUN_MATHLIB=0 ;;
    --no-docker)    RUN_DOCKER=0 ;;
    --ubuntu-only)  RUN_DEBIAN=0 ;;
    --debian-only)  RUN_UBUNTU=0 ;;
    --build-images) BUILD_IMAGES=1 ;;
    --quick)        QUICK=1; RUN_DOCKER=0 ;;
    --inner)        INNER=1; RUN_DOCKER=0 ;;
    --help|-h)
      grep '^#' "$0" | grep -v '^#!/' | sed 's/^# \{0,2\}//' | head -35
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
# LOCAL / INNER TESTS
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
  echo "  (--quick: running feature tests then stopping)"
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

echo "  [3c] if-without-parens feature"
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

echo "  [3d] multi-constraint generics [A][B]"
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

# ── 4. --strict smoke test ────────────────────────────────────────────────────
section "4. Effect-row --force-effects smoke test"
STRICT_SRC="$TMPDIR/strict_smoke.first"
cat > "$STRICT_SRC" << 'STRICT_EOF'
effect IO { testPrint(s: String) -> Unit; }
interaction<IO> greet() -> Unit { testPrint("hi"); }
interaction main() -> Unit { greet(); }
STRICT_EOF
# bare 'interaction main()' should fail with --force-effects
# (must pass -o so type checking runs — without -o the compiler only parses)
if "$FIRSTC" --force-effects -o "$TMPDIR/strict_smoke_out" "$STRICT_SRC" 2>"$TMPDIR/strict_err"; then
  fail "--force-effects: accepted bare interaction (should have rejected)"
else
  if grep -q "has no effect row" "$TMPDIR/strict_err"; then
    pass "--force-effects rejects bare interaction"
  else
    fail "--force-effects: exited non-zero but no 'effect row' error message"
    cat "$TMPDIR/strict_err"
  fi
fi
# interaction<IO> greet() should compile cleanly with --force-effects
STRICT_OK_SRC="$TMPDIR/strict_ok.first"
cat > "$STRICT_OK_SRC" << 'STRICT_EOF'
effect IO { testPrint(s: String) -> Unit; }
interaction<IO> main() -> Unit { testPrint("hello"); }
STRICT_EOF
if "$FIRSTC" --force-effects -o "$TMPDIR/strict_ok_out" "$STRICT_OK_SRC" 2>"$TMPDIR/strict_ok_err"; then
  pass "--force-effects accepts interaction<IO>"
else
  fail "--force-effects: rejected valid interaction<IO>"
  cat "$TMPDIR/strict_ok_err"
fi

# ── 5. first-examples ─────────────────────────────────────────────────────────
section "5. first-examples"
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

# ── 6. first-packages (packages-tests integration) ───────────────────────────
section "6. first-packages (integration)"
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

# ── 7. first-book examples ────────────────────────────────────────────────────
section "7. first-book examples"
if [[ ! -d "$FIRST_BOOK/examples" ]]; then
  skip "first-book examples" "not found at $FIRST_BOOK/examples"
else
  for dir in "$FIRST_BOOK/examples"/*/; do
    [[ -d "$dir" ]] || continue
    name="$(basename "$dir")"
    bk_out="$TMPDIR/bk_$name"
    bk_err="$TMPDIR/bk_$name.err"
    if (cd "$dir" && env \
          PATH="$BUILD_DIR/bin:$PATH" \
          FIRST_LIB_PATH="$LIB_DIR" \
          "$FIR_BIN" build -o "$bk_out" 2>"$bk_err" >/dev/null); then
      pass "$name"
    else
      NLINK_BK=$(grep -c "Linking failed\|_main.*referenced\|linker command failed" "$bk_err" 2>/dev/null || true)
      NERR_BK=$(grep "^error" "$bk_err" | grep -vc "Linking failed" 2>/dev/null || true)
      if [[ $NERR_BK -eq 0 && $NLINK_BK -gt 0 ]]; then
        pass "$name (typecheck OK)"
      else
        fail "$name: $(grep "^error" "$bk_err" | grep -v "Linking failed" | head -1 | sed 's|.*\[||;s|\].*: ||')"
      fi
    fi
  done
fi

# ── 8. first-packages in-package unit tests ───────────────────────────────────
section "8. first-packages (in-package unit tests)"
if [[ ! -d "$FIRST_PACKAGES" ]]; then
  skip "first-packages in-package" "not found at $FIRST_PACKAGES"
else
  for pkg_dir in "$FIRST_PACKAGES"/first-*/; do
    [[ -d "$pkg_dir/tests" ]] || continue
    pkg_name="$(basename "$pkg_dir")"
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

# ── 9. first-mathlib ──────────────────────────────────────────────────────────
if [[ $RUN_MATHLIB -eq 1 ]]; then
  section "9. first-mathlib modules"
  if [[ ! -d "$FIRST_MATHLIB" ]]; then
    skip "first-mathlib" "not found at $FIRST_MATHLIB"
  else
    for mod in \
      Logic/Basic Nat/Basic Int/Basic Real/Basic Rat/Basic \
      NumberTheory/Basic Algebra/Ring Algebra/Group Algebra/Field \
      Algebra/Module Order/Basic List/Basic Combinatorics/Basic; do
      src="$FIRST_MATHLIB/$mod.first"
      [[ -f "$src" ]] || { skip "$mod" "source not found"; continue; }
      out="$TMPDIR/ml_$(echo "$mod" | tr '/' '_').o"
      if FIRST_LIB_PATH="$LIB_DIR" "$FIRSTC" "$src" \
           --lib-path "$FIRST_MATHLIB" \
           --lib-path "$LIB_DIR" \
           -o "$out" 2>"$TMPDIR/err"; then
        pass "$mod"
      else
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
# DOCKER TESTS  (Ubuntu 22.04 + Debian 12, both Linux/amd64)
#
# Each container:
#   1. Builds the compiler from source (cmake + make)
#   2. Runs sections 1–9 (--inner --no-build)
# This catches build breakage across glibc versions before CI.
# ═══════════════════════════════════════════════════════════════════════════════
_docker_ensure_image() {
  local tag="$1"
  local dfile="$2"

  if [[ $BUILD_IMAGES -eq 1 ]] || ! docker image inspect "$tag" &>/dev/null; then
    echo "  Building image $tag from $dfile..."
    if docker build --platform linux/amd64 \
         -f "$PROJECT/$dfile" -t "$tag" "$PROJECT" \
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
  local bdir="$4"     # build-ci-ubuntu

  section "10/11. Docker [$distro — linux/amd64]"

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

  echo "  Building from source + running full suite on $distro/amd64..."
  if docker run --rm \
       --platform linux/amd64 \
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
         make -j\$(nproc) 2>&1 | tail -5
         install -m 644 runtime/libfirst_runtime.a /usr/local/lib/
         echo 'BUILD_OK'
         cd '$PROJECT'
         BUILD_DIR='$abs_bdir' bash scripts/pre-release.sh \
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
