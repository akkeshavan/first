#!/usr/bin/env bash
# Verifies a First 0.2.0 install: compiler version, stdlib presence, and
# compilation + execution of programs that exercise core features.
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
if echo "$VERSION_OUT" | grep -q "0.2.0"; then
    pass "firstc reports version 0.2.0"
else
    fail "unexpected version output: $VERSION_OUT"
fi

# ── 3. Stdlib directory present ──────────────────────────────────────────────
echo "[3] Stdlib directory"
# deb installs to /usr/lib/first (prefix=/usr); tarball+script installs to /usr/local/lib/first
LIB_DIR=""
for candidate in /usr/lib/first /usr/local/lib/first; do
    if [[ -d "$candidate" ]]; then LIB_DIR="$candidate"; break; fi
done
if [[ -n "$LIB_DIR" ]]; then
    COUNT="$(ls "$LIB_DIR"/*.first 2>/dev/null | wc -l)"
    pass "stdlib directory exists with $COUNT .first files"
else
    fail "stdlib directory $LIB_DIR not found"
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

# ── 5. Compile and run test programs ─────────────────────────────────────────
echo "[5] Compilation tests"
TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT

for src in /test-programs/*.first; do
    name="$(basename "$src" .first)"
    out="$TMPDIR/$name"
    if firstc "$src" -o "$out" 2>/tmp/firstc_err; then
        # Try to run it and check exit code
        if "$out" > /tmp/firstc_out 2>&1; then
            output="$(cat /tmp/firstc_out)"
            pass "$name compiled and ran (output: $output)"
        else
            fail "$name compiled but exited non-zero: $(cat /tmp/firstc_out)"
        fi
    else
        fail "$name failed to compile: $(cat /tmp/firstc_err)"
    fi
done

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
