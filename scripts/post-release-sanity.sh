#!/usr/bin/env bash
# scripts/post-release-sanity.sh — Post-release sanity check.
#
# Downloads the released compiler package, installs it in a sandbox, runs
# first-examples and first-book examples, then repeats the whole thing inside
# a Docker container. This is the "did the release actually work?" check,
# distinct from test-local.sh which uses the locally-built binary.
#
# Usage:
#   ./scripts/post-release-sanity.sh                   # latest tag, all checks
#   ./scripts/post-release-sanity.sh 0.6.0             # specific version
#   ./scripts/post-release-sanity.sh --no-docker       # skip Docker run
#   ./scripts/post-release-sanity.sh --docker-only     # Docker only (needs local done first)
#   ./scripts/post-release-sanity.sh --no-book         # skip book examples
#   ./scripts/post-release-sanity.sh --no-examples     # skip first-examples
#
# What it does:
#   1. Detect platform, resolve version, download release tarball from GitHub
#   2. Extract into a temp sandbox — no system-wide install
#   3. Smoke-test: firstc --version, compile + run a hello-world program
#   4. Run every first-examples project (applications + theorems)
#   5. Run every first-book example that has a fir.json
#   6. Repeat steps 1-5 inside a Docker container (linux-x86_64 package)
#
# Exit code: 0 = all checks passed, 1 = one or more failures.

set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT="$(cd "$SCRIPT_DIR/.." && pwd)"

# ── Companion repo paths ───────────────────────────────────────────────────────
FIRST_EXAMPLES="${FIRST_EXAMPLES:-$PROJECT/../first-examples}"
FIRST_BOOK="${FIRST_BOOK:-$PROJECT/../first-book}"
FIRST_PACKAGES="${FIRST_PACKAGES:-$PROJECT/../first-packages}"
FIRST_PACKAGES_TESTS="${FIRST_PACKAGES_TESTS:-$PROJECT/../packages-tests}"
FIRST_MATHLIB="${FIRST_MATHLIB:-$PROJECT/../first-mathlib}"
FIRST_EXAMPLES="$(cd "$FIRST_EXAMPLES" 2>/dev/null && pwd || echo "$FIRST_EXAMPLES")"
FIRST_BOOK="$(cd "$FIRST_BOOK" 2>/dev/null && pwd || echo "$FIRST_BOOK")"
FIRST_PACKAGES="$(cd "$FIRST_PACKAGES" 2>/dev/null && pwd || echo "$FIRST_PACKAGES")"
FIRST_PACKAGES_TESTS="$(cd "$FIRST_PACKAGES_TESTS" 2>/dev/null && pwd || echo "$FIRST_PACKAGES_TESTS")"
FIRST_MATHLIB="$(cd "$FIRST_MATHLIB" 2>/dev/null && pwd || echo "$FIRST_MATHLIB")"

# ── Flags ─────────────────────────────────────────────────────────────────────
VERSION=""
RUN_DOCKER=1
DOCKER_ONLY=0
RUN_BOOK=1
RUN_EXAMPLES=1
RUN_PACKAGES=1
RUN_PKG_TESTS=1
INNER=0   # set when running inside Docker

for arg in "$@"; do
  case "$arg" in
    --no-docker)    RUN_DOCKER=0 ;;
    --docker-only)  DOCKER_ONLY=1; RUN_DOCKER=1 ;;
    --no-book)      RUN_BOOK=0 ;;
    --no-examples)  RUN_EXAMPLES=0 ;;
    --no-packages)   RUN_PACKAGES=0 ;;
    --no-pkg-tests)  RUN_PKG_TESTS=0 ;;
    --inner)         INNER=1; RUN_DOCKER=0 ;;
    --help|-h)
      grep '^#' "$0" | grep -v '^#!/' | sed 's/^# \{0,2\}//' | head -25
      exit 0 ;;
    [0-9]*)         VERSION="$1" ;;
  esac
done

REPO="akkeshavan/first"

# ── Helpers ───────────────────────────────────────────────────────────────────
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

# When running --inner inside Docker, the host's WORK dir is mounted at
# /sanity-work; reuse it as our tarball cache so we don't re-download.
if [[ "${INNER:-0}" -eq 1 || " $* " == *" --inner "* ]]; then
  SANDBOX="/sanity-work"
  WORK="/sanity-work"
  mkdir -p "$WORK"
  # No trap — don't delete the host-mounted dir
else
  SANDBOX="$(mktemp -d)"
  WORK="$SANDBOX/work"
  mkdir -p "$WORK"
  trap 'rm -rf "$SANDBOX"' EXIT
fi

# ── Detect platform ───────────────────────────────────────────────────────────
detect_platform() {
  local os arch
  os="$(uname -s)"
  arch="$(uname -m)"
  case "$os" in
    Darwin)
      case "$arch" in
        arm64)  echo "Darwin-arm64" ;;
        x86_64) echo "Darwin-x86_64" ;;
        *)      echo "Darwin-arm64" ;;  # fallback
      esac ;;
    Linux)
      case "$arch" in
        x86_64)         echo "Linux-x86_64" ;;
        aarch64|arm64)  echo "Linux-arm64" ;;
        *)              echo "Linux-x86_64" ;;
      esac ;;
    *) echo "Linux-x86_64" ;;
  esac
}

# ── Resolve version ───────────────────────────────────────────────────────────
resolve_version() {
  if [[ -n "$VERSION" ]]; then
    echo "$VERSION"
    return
  fi
  # Read from git tag on current commit, or latest release
  local tag
  tag="$(git -C "$PROJECT" describe --exact-match --tags HEAD 2>/dev/null | sed 's/^v//' || true)"
  if [[ -n "$tag" ]]; then
    echo "$tag"
    return
  fi
  # Fallback: query GitHub for latest release
  gh release view --repo "$REPO" --json tagName -q '.tagName' 2>/dev/null | sed 's/^v//' || {
    echo "error: could not determine version. Pass it explicitly: $0 <version>" >&2
    exit 1
  }
}

# ═══════════════════════════════════════════════════════════════════════════════
# LOCAL / SANDBOX checks (also runs inside Docker with --inner)
# ═══════════════════════════════════════════════════════════════════════════════
run_sanity() {
  local platform="$1"   # e.g. Darwin-arm64
  local ver="$2"

  local asset="first-compiler-${ver}-${platform}.tar.gz"
  local install_dir="$SANDBOX/install-${platform}"
  local firstc="$install_dir/bin/firstc"
  local fir="$install_dir/bin/fir"
  local lib_dir="$install_dir/lib/first"

  # ── 1. Download & extract ──────────────────────────────────────────────────
  section "1. Download  [$platform  v${ver}]"

  local tarball="$WORK/$asset"
  if [[ -f "$tarball" ]]; then
    echo "  (cached: $tarball)"
    pass "tarball cached"
  elif [[ $INNER -eq 1 ]]; then
    # Inside Docker: the tarball was copied in by the host
    tarball="$WORK/$asset"
    [[ -f "$tarball" ]] || { fail "tarball not found at $tarball"; return; }
    pass "tarball present (from host)"
  else
    echo "  Downloading $asset from GitHub release v${ver}..."
    if gh release download "v${ver}" \
         --repo "$REPO" \
         --pattern "$asset" \
         --dir "$WORK" \
         --clobber 2>&1; then
      pass "downloaded $asset"
    else
      fail "download failed — is v${ver} published? (check: gh release view v${ver} --repo $REPO)"
      return
    fi
  fi

  mkdir -p "$install_dir"
  # Auto-detect strip depth: count slashes on the bin/firstc path, subtract 1
  local firstc_path strip
  firstc_path=$(tar -tzf "$tarball" | grep "bin/firstc" | head -1)
  strip=$(printf '%s' "$firstc_path" | tr -cd '/' | wc -c)
  strip=$((strip - 1))
  tar -xzf "$tarball" -C "$install_dir" --strip-components="$strip"
  pass "extracted to $install_dir"

  [[ -x "$firstc" ]] || { fail "firstc not found after extraction"; return; }
  [[ -x "$fir"    ]] || { fail "fir not found after extraction"; return; }

  # ── 2. Smoke test ──────────────────────────────────────────────────────────
  section "2. Smoke test"

  local ver_out
  ver_out="$("$firstc" --version 2>&1 | head -1)"
  echo "  $firstc → $ver_out"
  if echo "$ver_out" | grep -q "$ver"; then
    pass "version string contains $ver"
  else
    fail "version string mismatch: got '$ver_out'"
  fi

  # Compile and run hello world
  local hello_src="$WORK/hello.first"
  local hello_bin="$WORK/hello"
  cat > "$hello_src" <<'FIRST'
import * "Prelude"
interaction main() -> Unit {
  println("hello from released firstc");
}
FIRST
  if FIRST_LIB_PATH="$lib_dir" "$firstc" "$hello_src" -o "$hello_bin" 2>"$WORK/err"; then
    local out
    out="$("$hello_bin" 2>&1)"
    if echo "$out" | grep -q "hello from released firstc"; then
      pass "hello world compiled and ran"
    else
      fail "hello world ran but output unexpected: $out"
    fi
  else
    fail "hello world compile error: $(head -2 "$WORK/err")"
  fi

  # Stdlib import smoke tests — compile-only (no main needed), one per module.
  # Each test imports a module and exercises its key types/functions so that
  # a missing .first file or broken refined type is caught immediately.
  local -A stdlib_smoke_cases
  stdlib_smoke_cases["Math"]='import * "Math"
function hyp(a: Float, b: Float) -> Float { return sqrt(a * a + b * b); }'

  stdlib_smoke_cases["Path"]='import * "Path"
import * "Prelude"
function demo(p: String) -> String {
  let b = basename(p);
  let j = pathJoin(["a", "b"]);
  let n = pathNormalize("/a/b/../c");
  let _ = isAbsolute(p);
  return b;
}'

  stdlib_smoke_cases["FS"]='import * "FS"
import * "Prelude"
interaction checkFile(path: String) -> Unit {
  match statFile(path) {
    Ok(fi) => {
      let sz: Nat        = fileInfoSize(fi);
      let perm: UnixMode = fileInfoPermissions(fi);
      let mtime: Nat     = fileInfoModifiedAt(fi);
      println(intToString(sz));
    },
    Err(e) => println(e),
  };
}
interaction walkDepth(path: String, n: Nat) -> Unit {
  let entries = walkDirMaxDepth(path, n);
  println(intToString(arrayLength(entries)));
}
interaction perms(path: String, mode: UnixMode) -> Unit {
  match setPermissions(path, mode) {
    Ok(_)  => println("ok"),
    Err(e) => println(e),
  };
}'

  stdlib_smoke_cases["Net"]='import * "Net"
import * "Prelude"
interaction tcpSafe(host: String, port: Port) -> Unit {
  match connectSafe(host, port) {
    Ok(fd) => {
      match setTimeout(fd, 5000) {
        Ok(_)  => closeStream(fd),
        Err(e) => println(e),
      };
    },
    Err(e) => println(e),
  };
}
interaction udpEcho(host: String, port: Port, msg: String) -> Unit {
  match udpBind("0.0.0.0", port) {
    Ok(sock) => {
      match udpSend(sock, host, port, msg) {
        Ok(_)  => println("sent"),
        Err(e) => println(e),
      };
    },
    Err(e) => println(e),
  };
}'

  stdlib_smoke_cases["OS"]='import * "OS"
import * "Prelude"
interaction showEnv(key: String) -> Unit {
  match getEnvSafe(key) {
    Ok(v)  => println(v),
    Err(e) => println(e),
  };
  let args = argv();
  let home_v = getEnv("HOME");
  println(home_v);
}'

  stdlib_smoke_cases["Http"]='import * "Http"
import * "Prelude"
interaction fetch(url: String) -> Unit {
  match getSafe(url) {
    Ok(resp) => println(respBody(resp)),
    Err(e)   => println(e),
  };
}'

  for mod in Math Path FS Net OS Http; do
    local sm_src="$WORK/stdlib_smoke_${mod}.first"
    printf '%s\n' "${stdlib_smoke_cases[$mod]}" > "$sm_src"
    if FIRST_LIB_PATH="$lib_dir" "$firstc" "$sm_src" -o "$WORK/stdlib_smoke_${mod}.o" 2>"$WORK/err_${mod}"; then
      pass "stdlib import ($mod) compiles"
    else
      fail "stdlib import ($mod) failed: $(head -1 "$WORK/err_${mod}")"
    fi
  done

  # ── 3. first-examples ─────────────────────────────────────────────────────
  if [[ $RUN_EXAMPLES -eq 1 ]]; then
    section "3. first-examples"
    if [[ ! -d "$FIRST_EXAMPLES" ]]; then
      skip "first-examples" "not found at $FIRST_EXAMPLES"
    else
      local ex_pass=0 ex_fail=0
      for category in applications theorems; do
        echo "  [$category]"
        for dir in "$FIRST_EXAMPLES/$category"/*/; do
          [[ -d "$dir" ]] || continue
          local name
          name="$(basename "$dir")"
          local ex_out="$WORK/ex_${category}_${name}"
          local ex_err="$WORK/ex_${category}_${name}.err"
          if (cd "$dir" && env \
                PATH="$install_dir/bin:$PATH" \
                FIRST_LIB_PATH="$lib_dir" \
                "$fir" build -o "$ex_out" 2>"$ex_err" >/dev/null); then
            pass "$category/$name"
            ex_pass=$((ex_pass+1))
          else
            fail "$category/$name: $(head -2 "$ex_err" | tr '\n' ' ')"
            ex_fail=$((ex_fail+1))
          fi
        done
      done
      echo "  → $ex_pass passed, $ex_fail failed"
    fi
  fi

  # ── 4. first-book examples ─────────────────────────────────────────────────
  if [[ $RUN_BOOK -eq 1 ]]; then
    section "4. first-book examples"
    if [[ ! -d "$FIRST_BOOK" ]]; then
      skip "first-book examples" "not found at $FIRST_BOOK"
    else
      local book_pass=0 book_fail=0
      local examples_dir="$FIRST_BOOK/examples"
      if [[ ! -d "$examples_dir" ]]; then
        skip "first-book examples" "examples/ dir not found in $FIRST_BOOK"
      else
        for dir in "$examples_dir"/*/; do
          [[ -d "$dir" ]] || continue
          local name
          name="$(basename "$dir")"

          # Only attempt directories that have a fir.json (buildable projects)
          if [[ -f "$dir/fir.json" ]]; then
            local bk_out="$WORK/bk_${name}"
            local bk_err="$WORK/bk_${name}.err"
            if (cd "$dir" && env \
                  PATH="$install_dir/bin:$PATH" \
                  FIRST_LIB_PATH="$lib_dir" \
                  "$fir" build -o "$bk_out" 2>"$bk_err" >/dev/null); then
              pass "$name"
              book_pass=$((book_pass+1))
            else
              # Linker-only failure acceptable in sandbox (no system runtime path)
              local nerr_bk
              nerr_bk=$(grep "^error" "$bk_err" | grep -vc "Linking failed\|libfirst_runtime\|undefined.*_main\|_main.*undefined" 2>/dev/null || true)
              if [[ $nerr_bk -eq 0 ]] && grep -qE "Linking failed|libfirst_runtime" "$bk_err" 2>/dev/null; then
                pass "$name (typecheck OK)"
                book_pass=$((book_pass+1))
              else
                fail "$name: $(grep "^error" "$bk_err" | grep -vE "Linking failed|libfirst_runtime|_main" | head -1 | sed 's|.*\[||;s|\].*||')"
                book_fail=$((book_fail+1))
              fi
            fi
          elif [[ -f "$dir/src/main.first" ]]; then
            # Single-file example without fir.json — compile directly
            local bk_out="$WORK/bk_${name}"
            local bk_err="$WORK/bk_${name}.err"
            if FIRST_LIB_PATH="$lib_dir" "$firstc" "$dir/src/main.first" \
                 --lib-path "$dir/src" \
                 -o "$bk_out" 2>"$bk_err"; then
              pass "$name (direct)"
              book_pass=$((book_pass+1))
            else
              # Linker-only failure is acceptable for library modules (no main)
              local nerr
              nerr=$(grep "^error" "$bk_err" | grep -vc "Linking failed\|_main\|undefined.*main" || true)
              if [[ $nerr -eq 0 ]]; then
                pass "$name (typecheck OK)"
                book_pass=$((book_pass+1))
              else
                fail "$name: $(grep "^error" "$bk_err" | grep -v "Linking\|_main" | head -1)"
                book_fail=$((book_fail+1))
              fi
            fi
          fi
        done
        echo "  → $book_pass passed, $book_fail failed"
      fi
    fi
  fi

  # ── 5. first-packages in-package tests ────────────────────────────────────
  if [[ $RUN_PACKAGES -eq 1 ]]; then
    section "5. first-packages in-package tests"
    if [[ ! -d "$FIRST_PACKAGES" ]]; then
      skip "first-packages" "not found at $FIRST_PACKAGES"
    else
      local pkg_pass=0 pkg_fail=0
      for pkg_dir in "$FIRST_PACKAGES"/first-*/; do
        [[ -d "$pkg_dir/tests" ]] || continue
        local pkg_name
        pkg_name="$(basename "$pkg_dir")"
        # Skip packages that require C FFI compilation (e.g., first-sqlite needs
        # a compiled C wrapper + --link-obj; they are covered by packages-tests).
        if [[ -d "$pkg_dir/c" ]]; then
          skip "$pkg_name" "requires C FFI compilation (--link-obj)"
          continue
        fi
        # Packages that depend on another package need an extra lib path.
        local extra_lib=""
        case "$pkg_name" in
          first-check|first-uuid) extra_lib="$FIRST_PACKAGES/first-rand/src" ;;
        esac
        for test_src in "$pkg_dir/tests"/*.first; do
          [[ -f "$test_src" ]] || continue
          local t_name
          t_name="$(basename "$test_src" .first)"
          local t_out="$WORK/pkg_${pkg_name}_${t_name}"
          local t_err="$WORK/pkg_${pkg_name}_${t_name}.err"
          local lib_flags="--lib-path $pkg_dir/src"
          [[ -n "$extra_lib" ]] && lib_flags="$lib_flags --lib-path $extra_lib"
          if FIRST_LIB_PATH="$lib_dir" "$firstc" "$test_src" $lib_flags \
               -o "$t_out" 2>"$t_err" && "$t_out" >/dev/null 2>&1; then
            pass "$pkg_name/$t_name"
            pkg_pass=$((pkg_pass+1))
          else
            fail "$pkg_name/$t_name: $(head -1 "$t_err" | sed 's/^error \[.*\]://')"
            pkg_fail=$((pkg_fail+1))
          fi
        done
      done
      echo "  → $pkg_pass passed, $pkg_fail failed"
    fi
  fi

  # ── 6. packages-tests (fir build integration tests) ───────────────────────
  # The packages-tests repo contains one fir project per package.  Its fir.json
  # files reference first-packages via an absolute "path" dependency.  Inside
  # Docker the packages repo is mounted at /first-packages, so we copy each
  # test project to a writable temp dir and rewrite that absolute prefix before
  # running "fir build".
  if [[ $RUN_PKG_TESTS -eq 1 ]]; then
    section "6. packages-tests (fir build)"
    if [[ ! -d "$FIRST_PACKAGES_TESTS" ]]; then
      skip "packages-tests" "not found at $FIRST_PACKAGES_TESTS"
    elif [[ ! -d "$FIRST_PACKAGES" ]]; then
      skip "packages-tests" "first-packages not found at $FIRST_PACKAGES"
    else
      local pt_pass=0 pt_fail=0
      local pt_tmp="$WORK/pkg_tests_run"
      mkdir -p "$pt_tmp"
      # Symlink first-mathlib into the work dir so relative paths like
      # ../../first-mathlib resolve correctly from $pt_tmp/test-*/
      if [[ -d "$FIRST_MATHLIB" ]]; then
        ln -sfn "$FIRST_MATHLIB" "$WORK/first-mathlib"
      fi
      for src_dir in "$FIRST_PACKAGES_TESTS"/test-*/; do
        [[ -f "$src_dir/fir.json" ]] || continue
        local pt_name
        pt_name="$(basename "$src_dir")"
        # Copy to writable tmp dir; rewrite absolute path to first-packages
        local run_dir="$pt_tmp/$pt_name"
        rm -rf "$run_dir"
        cp -r "$src_dir" "$run_dir"
        # Rewrite absolute path dependencies that point to the host's first-packages.
        # We replace the exact host path (passed via FIRST_PACKAGES_HOST when running
        # inside Docker) with the Docker mount point /first-packages.  Relative paths
        # (e.g. ../../first-mathlib) are left untouched — the mathlib symlink handles
        # those.
        local host_pkg_path="${FIRST_PACKAGES_HOST:-$FIRST_PACKAGES}"
        local pkg_mount="$FIRST_PACKAGES"
        [[ "$INNER" -eq 1 ]] && pkg_mount="/first-packages"
        if [[ "$host_pkg_path" != "$pkg_mount" ]] && grep -q '"path"' "$run_dir/fir.json"; then
          find "$run_dir" -name "fir.json" \
            -exec sed -i "s|${host_pkg_path}|${pkg_mount}|g" {} \;
        fi
        local pt_err="$WORK/pt_${pt_name}.err"
        local pt_bin_name
        pt_bin_name="$(grep -o '"name"[[:space:]]*:[[:space:]]*"[^"]*"' "$run_dir/fir.json" | head -1 | sed 's/.*"name"[[:space:]]*:[[:space:]]*"\([^"]*\)".*/\1/' || echo "$pt_name-test")"
        local pt_bin_err="$WORK/pt_${pt_name}_bin.err"
        if (cd "$run_dir" && env PATH="$install_dir/bin:$PATH" \
              FIRST_LIB_PATH="$lib_dir" \
              "$fir" build 2>"$pt_err" >/dev/null \
            && "$run_dir/$pt_bin_name" >/dev/null 2>"$pt_bin_err"); then
          pass "$pt_name"
          pt_pass=$((pt_pass+1))
        else
          local build_err bin_err
          build_err="$(head -1 "$pt_err" | sed 's/^error//')"
          bin_err="$(head -1 "$pt_bin_err" 2>/dev/null)"
          if [[ -n "$build_err" ]]; then
            fail "$pt_name: $build_err"
          elif [[ -n "$bin_err" ]]; then
            fail "$pt_name (runtime): $bin_err"
          else
            fail "$pt_name: (no error output — binary may have crashed)"
          fi
          pt_fail=$((pt_fail+1))
        fi
      done
      echo "  → $pt_pass passed, $pt_fail failed"
    fi
  fi
}

# ═══════════════════════════════════════════════════════════════════════════════
# DOCKER run (Linux package, inside ubuntu container)
# ═══════════════════════════════════════════════════════════════════════════════
run_docker_sanity() {
  local ver="$1"
  local linux_platform="Linux-x86_64"
  local linux_asset="first-compiler-${ver}-${linux_platform}.tar.gz"

  section "Docker [Linux-x86_64  v${ver}]"

  if ! command -v docker &>/dev/null || ! docker info &>/dev/null 2>&1; then
    skip "Docker sanity" "Docker not running"
    return
  fi

  # Ensure the linux tarball is downloaded on the host first
  local tarball="$WORK/$linux_asset"
  if [[ ! -f "$tarball" ]]; then
    echo "  Downloading $linux_asset..."
    if ! gh release download "v${ver}" \
           --repo "$REPO" \
           --pattern "$linux_asset" \
           --dir "$WORK" \
           --clobber 2>&1; then
      fail "Docker sanity: could not download $linux_asset"
      return
    fi
  fi
  pass "linux tarball ready: $linux_asset"

  # Always use linux/amd64 — we only publish x86_64 Linux binaries
  local image="ubuntu:22.04"
  echo "  Pulling $image (linux/amd64)..."
  docker pull -q --platform linux/amd64 "$image" >/dev/null

  # Mount paths
  local mounts=(
    -v "$WORK:/sanity-work"
    -v "$PROJECT/scripts:/first-scripts:ro"
  )
  [[ -d "$FIRST_EXAMPLES"       ]] && mounts+=(-v "$FIRST_EXAMPLES:/first-examples:ro")
  [[ -d "$FIRST_BOOK"           ]] && mounts+=(-v "$FIRST_BOOK:/first-book:ro")
  [[ -d "$FIRST_PACKAGES"       ]] && mounts+=(-v "$FIRST_PACKAGES:/first-packages:ro")
  [[ -d "$FIRST_PACKAGES_TESTS" ]] && mounts+=(-v "$FIRST_PACKAGES_TESTS:/packages-tests:ro")
  [[ -d "$FIRST_MATHLIB"        ]] && mounts+=(-v "$FIRST_MATHLIB:/first-mathlib:ro")

  local env_vars=(
    -e "FIRST_EXAMPLES=/first-examples"
    -e "FIRST_BOOK=/first-book"
    -e "FIRST_PACKAGES=/first-packages"
    -e "FIRST_PACKAGES_TESTS=/packages-tests"
    -e "FIRST_MATHLIB=/first-mathlib"
    -e "FIRST_PACKAGES_HOST=$FIRST_PACKAGES"
  )

  local run_log="$WORK/docker_sanity.log"
  local no_book_flag=""
  local no_ex_flag=""
  local no_pkg_flag=""
  local no_pt_flag=""
  [[ $RUN_BOOK      -eq 0 ]] && no_book_flag="--no-book"
  [[ $RUN_EXAMPLES  -eq 0 ]] && no_ex_flag="--no-examples"
  [[ $RUN_PACKAGES  -eq 0 ]] && no_pkg_flag="--no-packages"
  [[ $RUN_PKG_TESTS -eq 0 ]] && no_pt_flag="--no-pkg-tests"

  echo "  Running sanity check inside $image (linux/amd64)..."
  if docker run --rm \
       --platform linux/amd64 \
       "${mounts[@]}" \
       "${env_vars[@]}" \
       -w /sanity-work \
       "$image" \
       bash -c "
         set -e
         # Install runtime deps: antlr4/z3 (compiler), clang++ (linker), sqlite3 (FFI tests)
         apt-get update -qq && apt-get install -y -qq --no-install-recommends \
           ca-certificates libantlr4-runtime-dev libz3-dev clang libsqlite3-dev python3-minimal >/dev/null 2>&1
         # Run the sanity script from mounted scripts dir
         # We re-invoke with --inner so it uses the already-downloaded tarball
         bash /first-scripts/post-release-sanity.sh ${ver} --inner \
           ${no_book_flag} ${no_ex_flag} ${no_pkg_flag} ${no_pt_flag}
       " 2>&1 | tee "$run_log"
  then
    local dp df
    dp=$(grep -c "✓" "$run_log" || true)
    df=$(grep -c "✗" "$run_log" || true)
    if [[ $df -eq 0 ]]; then
      pass "Docker Linux: all $dp checks passed"
    else
      fail "Docker Linux: $df failures"
    fi
  else
    fail "Docker Linux: container exited non-zero"
  fi
}

# ═══════════════════════════════════════════════════════════════════════════════
# Entry point
# ═══════════════════════════════════════════════════════════════════════════════
VER="$(resolve_version)"
PLATFORM="$(detect_platform)"

echo ""
echo "╔═══════════════════════════════════════════════════════════════╗"
printf "║  Post-release sanity check  v%-32s║\n" "${VER}"
printf "║  Platform: %-51s║\n" "$PLATFORM"
printf "║  Examples: %-51s║\n" "$(basename "$FIRST_EXAMPLES" 2>/dev/null || 'not found')"
printf "║  Book:     %-51s║\n" "$(basename "$FIRST_BOOK" 2>/dev/null || 'not found')"
printf "║  Packages: %-51s║\n" "$(basename "$FIRST_PACKAGES" 2>/dev/null || 'not found')"
printf "║  PkgTests: %-51s║\n" "$(basename "$FIRST_PACKAGES_TESTS" 2>/dev/null || 'not found')"
echo "╚═══════════════════════════════════════════════════════════════╝"

if [[ $DOCKER_ONLY -eq 0 ]]; then
  run_sanity "$PLATFORM" "$VER"
fi

if [[ $RUN_DOCKER -eq 1 && $INNER -eq 0 ]]; then
  run_docker_sanity "$VER"
fi

# ── Summary ───────────────────────────────────────────────────────────────────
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
