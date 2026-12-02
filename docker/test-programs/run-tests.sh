#!/usr/bin/env bash
# Verifies a First install: compiler version, stdlib presence, and
# compilation + execution of programs that exercise core features,
# the package manager (fir), and FFI (--link-obj / --link-lib).
set -e

PASS=0
FAIL=0
ERRORS=""

pass() { echo "  PASS: $1"; PASS=$((PASS+1)); }
fail() { echo "  FAIL: $1"; FAIL=$((FAIL+1)); ERRORS="${ERRORS}\n  - $1"; }

echo "============================================"
echo " First install verification"
echo "============================================"
echo ""

# ── 1. Compiler on PATH ──────────────────────────────────────────────────────
echo "[1] Compiler"
if command -v firstc &>/dev/null; then
    pass "firstc found at $(command -v firstc)"
else
    fail "firstc not found on PATH"
fi

# ── 2. Version string ────────────────────────────────────────────────────────
echo "[2] Version"
VERSION_OUT="$(firstc --version 2>&1 || true)"
if echo "$VERSION_OUT" | grep -qE "firstc version [0-9]+\.[0-9]+\.[0-9]+"; then
    pass "firstc reports version: $VERSION_OUT"
else
    fail "unexpected version output: $VERSION_OUT"
fi

# Check fir is also present
if command -v fir &>/dev/null; then
    pass "fir found at $(command -v fir)"
else
    fail "fir not found on PATH"
fi

# ── 3. Stdlib directory present ──────────────────────────────────────────────
echo "[3] Stdlib directory"
LIB_DIR=""
FIRSTC_PATH="$(command -v firstc 2>/dev/null)"
if [[ -n "$FIRSTC_PATH" ]]; then
    _prefix="$(cd "$(dirname "$FIRSTC_PATH")/.." && pwd)"
    for candidate in "${_prefix}/lib/first" /usr/lib/first /usr/local/lib/first; do
        if [[ -d "$candidate" ]]; then LIB_DIR="$candidate"; break; fi
    done
fi
if [[ -n "$LIB_DIR" ]]; then
    COUNT="$(ls "$LIB_DIR"/*.first 2>/dev/null | wc -l)"
    pass "stdlib directory exists with $COUNT .first files"
else
    fail "stdlib directory not found"
fi

# ── 4. Key stdlib modules present ────────────────────────────────────────────
echo "[4] Stdlib modules"
for mod in Prelude Vec Nat Int Algebra Analysis CategoryTheory MeasureTheory \
           Topology Macro Tactics NumberTheory; do
    if [[ -n "$LIB_DIR" && -f "$LIB_DIR/${mod}.first" ]]; then
        pass "${mod}.first present"
    else
        fail "${mod}.first MISSING"
    fi
done

# ── 5. Compile and run .first test programs ───────────────────────────────────
echo "[5] Compilation tests (.first files)"
TMPDIR_BASE="$(mktemp -d)"
trap 'rm -rf "$TMPDIR_BASE"' EXIT
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
TMPDIR="$TMPDIR_BASE/compile"
mkdir -p "$TMPDIR"

for src in "$SCRIPT_DIR"/0[1-7]_*.first; do
    [[ -e "$src" ]] || continue
    name="$(basename "$src" .first)"
    out="$TMPDIR/$name"
    if firstc "$src" -o "$out" 2>/tmp/firstc_err; then
        if "$out" > /tmp/firstc_out 2>&1; then
            output="$(cat /tmp/firstc_out)"
            pass "$name: $(echo "$output" | head -1)"
        else
            fail "$name compiled but exited non-zero: $(cat /tmp/firstc_out)"
        fi
    else
        fail "$name failed to compile: $(cat /tmp/firstc_err)"
    fi
done

# ── 6. fir package manager ───────────────────────────────────────────────────
echo "[6] fir package manager"
FIR_TMPDIR="$TMPDIR_BASE/fir_project"
cp -r "$SCRIPT_DIR/10_fir_project" "$FIR_TMPDIR"

(
    cd "$FIR_TMPDIR"
    if fir run > /tmp/fir_run 2>&1; then
        pass "fir run: $(grep -v '^Building\|^Built' /tmp/fir_run | head -1)"
    else
        fail "fir run failed: $(cat /tmp/fir_run)"
    fi
)

# ── 7. FFI: --link-obj (C add function) ──────────────────────────────────────
echo "[7] FFI --link-obj"
FFI_TMP="$TMPDIR_BASE/ffi"
mkdir -p "$FFI_TMP"

# Compile the C helper
if cc -c "$SCRIPT_DIR/08_ffi_add.c" -o "$FFI_TMP/ffi_add.o" 2>/tmp/cc_err; then
    pass "cc: compiled 08_ffi_add.c"
else
    fail "cc: failed to compile 08_ffi_add.c: $(cat /tmp/cc_err)"
fi

if firstc "$SCRIPT_DIR/08_ffi_add.first" \
       --link-obj "$FFI_TMP/ffi_add.o" \
       -o "$FFI_TMP/ffi_add_test" 2>/tmp/firstc_err; then
    if "$FFI_TMP/ffi_add_test" > /tmp/ffi_out 2>&1; then
        pass "--link-obj FFI: $(cat /tmp/ffi_out)"
    else
        fail "--link-obj FFI binary exited non-zero: $(cat /tmp/ffi_out)"
    fi
else
    fail "--link-obj firstc failed: $(cat /tmp/firstc_err)"
fi

# ── 8. FFI: --link-lib sqlite3 ───────────────────────────────────────────────
echo "[8] FFI --link-lib sqlite3"
SQ_TMP="$TMPDIR_BASE/sqlite"
mkdir -p "$SQ_TMP"

if command -v pkg-config &>/dev/null && pkg-config --exists sqlite3 2>/dev/null; then
    SQ_CFLAGS="$(pkg-config --cflags sqlite3)"
else
    SQ_CFLAGS=""
fi

# Compile the C wrapper
if cc -c $SQ_CFLAGS "$SCRIPT_DIR/09_sqlite_wrap.c" -o "$SQ_TMP/sqlite_wrap.o" 2>/tmp/cc_err; then
    pass "cc: compiled 09_sqlite_wrap.c"
else
    fail "cc: failed to compile 09_sqlite_wrap.c: $(cat /tmp/cc_err)"
fi

if firstc "$SCRIPT_DIR/09_sqlite.first" \
       --link-obj "$SQ_TMP/sqlite_wrap.o" \
       --link-lib sqlite3 \
       -o "$SQ_TMP/sqlite_test" 2>/tmp/firstc_err; then
    if "$SQ_TMP/sqlite_test" > /tmp/sq_out 2>&1; then
        pass "--link-lib sqlite3: $(cat /tmp/sq_out)"
    else
        fail "sqlite test binary exited non-zero: $(cat /tmp/sq_out)"
    fi
else
    fail "sqlite firstc failed: $(cat /tmp/firstc_err)"
fi

# ── Summary ──────────────────────────────────────────────────────────────────
echo ""
echo "============================================"
echo " Results: $PASS passed, $FAIL failed"
echo "============================================"

if [[ $FAIL -gt 0 ]]; then
    echo -e "Failures:$ERRORS"
    exit 1
fi

echo "All checks passed."
