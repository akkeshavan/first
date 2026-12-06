# First Language — TODO

Target: **v0.6.0** — all items below, then `first-serde` package, then release.
Build and test locally before any push or release (`scripts/release.sh 0.6.0`).

---

## 1. Compiler Bug Fixes (must ship)

- [ ] **Record field access through named type aliases** *(verified v0.5.7)* — `let x = f()` where `f() -> MyRecord` loses record type info; `x.field` → "record type information not available". Workaround: `let x: MyRecord = f()`. Fix: `let`-binding inference should preserve the aliased record type through to field-access resolution.

- [ ] **Result<T,E> match arm type inference** *(verified v0.5.7)* — when both arms return a `Result`, the second arm fails: "Match case body type mismatch". Workaround: extract each arm into a typed helper function so the return type is pinned. Fix: type-checker should unify both arms against the declared return type.

- [ ] **Generic Prelude specialisation — linker error** *(verified v0.5.7)* — calling `andThen` (or any generic Prelude HOF) → `Undefined symbols: _andThen`. Workaround: write a local monomorphic wrapper. Fix: compiler must emit a specialised copy of the generic function at each call site.

- [ ] **Vec transitive linking — linker error** *(verified v0.5.7)* — `vecConcat` → `Undefined symbols: _vecConcat`; `safeGet` similarly. Root cause: `vecConcat` calls `concat` from Array.first which isn't transitively linked. Workaround: use `vzip`, direct indexing, `arrayLength`. Fix: include transitive stdlib deps in the link step.

- [ ] **`interaction` not usable as parameter type** *(verified v0.5.7)* — `interaction foo(f: interaction() -> Unit)` → "Syntax error: expected type". No workaround. Fix: parser should accept `interaction(T) -> U` as a first-class type in parameter positions.

- [ ] **`JsonValue` ADT and handle API silently incompatible** *(verified v0.5.7)* — `getField`, `getStr`, `getNum`, `isStr`, etc. are handle-only functions (operate on `Int` handles from `parseJson`). Calling them on a `JsonValue` ADT value (`JsonObject(...)`, `JsonString(...)`) silently returns empty string / 0 / crashes instead of a type error. No workaround beyond using the correct API. Fix: type-checker should reject `getField(v, k)` when `v: JsonValue`; alternatively unify the two APIs.

- [x] **`floatToInt` / `intToFloat` missing from stdlib** *(fixed v0.6.0)* — added `floatToInt(x: Float) -> Int` (truncates toward zero) and `intToFloat(n: Int) -> Float`; type checker, IR gen (`first_float_to_int` / `first_int_to_float`), and runtime all updated.

- [x] **`boolToString` missing from stdlib** *(fixed v0.6.0)* — was already in IR gen and runtime; type checker now recognises it as a built-in alongside `intToString` / `floatToString`.

- [x] **Multi-module linking** — fixed; external symbol declarations now correctly emitted
- [x] **Closure capture** — `closureVarNames_` set tracks lambda-bound variables; `visitFunctionCallExpr` routes to `invokeClosure`
- [x] **`select` is stubbed** — fixed: `first_channel_select` runtime with blocking condvar; IR generator emits channel-array + switch dispatch
- [x] **Purity tracking** — interactions called from pure functions now produce a compiler error
- [x] **Type name formatting in errors** — `typeToString` helper produces human-readable type names in error messages
- [x] **Fix `lookupTarget` deprecation** — using `Triple` overload
- [x] **Fix `PointerType::get` deprecation** — using context overload
- [x] **`derive(ToString)` broken for generic types** — now emits a proper compiler error
- [x] **UTF-8 string slicing** — `slice()` and `charAt()` now navigate by code points, not bytes

---

## 2. Language Features

### 2.1 Error handling
- [x] **`Result<T, E>` in Prelude** — `Ok(T) | Err(E)` sum type; `ok`, `err`, `mapResult`, `andThen`, `unwrapOr`
- [x] **`?` propagation operator** — in interactions, `expr?` returns `Err(e)` early if `expr` is `Err`; desugars to a match + early return

### 2.2 `loop` / `break` (interaction-only)
- [x] **Grammar** — `loop { stmts }` and `break` handled as contextual keywords; illegal inside `function`
- [x] **Parser** — parse `loop` block and `break` statement; assignment and contextual keywords work in block expressions
- [x] **Type checker** — enforces interaction-only; `break` only valid directly inside a `loop`
- [x] **IR codegen** — `loop` → unconditional branch to header block; `break` → branch to exit block

### 2.3 FFI (`extern` declarations)
- [x] **Grammar** — `extern function name(params) -> T;` and `extern interaction name(params) -> T;`
- [x] **Parser / AST** — marks symbol as externally linked via `isExtern_` flag and empty body (`isSignature()`)
- [x] **Type checker** — `extern function` is pure (no I/O), `extern interaction` is effectful; enforced at call sites
- [x] **IR codegen** — emits `declare` for extern symbols (via `isSignature()` path in IR generator)
- [x] **Calling convention** — String → `ptr readonly` (`char*`); Int → `i64`; Bool → `i1`

### 2.4 Channels (complete `select`)
- [x] **`Channel<T>` type** — unbounded FIFO; `channel()`, `send(ch, val)`, `recv(ch)` as interaction built-ins; type annotation required for element type (`let ch: Channel<Int> = channel()`)
- [x] **`select` IR** — polling spin-loop over `try_recv`; `else` branch for non-blocking; real blocking select without else spins until a branch fires

### 2.5 Refinement types (predicate discharge)
- [x] **SMT integration** — Z3 linked as optional library (`FIRST_HAS_Z3`); integrated into type checker and test suite
- [x] **Discharge assignments** — `let x: {{ v: T where P }} = e` discharges `P[v := e]` via Z3 (or direct eval fallback for literals without Z3)
- [x] **Discharge function call sites** — `f(x: {{ n: Int where n > 0 }})` checks actual argument satisfies predicate at call site
- [x] **Discharge return values** — `function f() -> {{ n: Int where n > 0 }}` checks return expressions satisfy predicate
- [x] **Refinement subtyping** — `{{ x: Int where x > 5 }} <: {{ x: Int where x > 0 }}` via Z3 implication check (UNSAT of P_from ∧ ¬P_to); `checkRefinementImplication` in type checker
- [x] **Float predicate support** — `{{ v: Float where v > 0.0 }}` discharged via Z3 real sort
- [x] **Counterexample output** — Z3 model printed in error when predicate is violated
- [x] **Prelude refined types** — `Nat = {{ n: Int where n >= 0 }}`, `Pos = {{ n: Int where n > 0 }}` in Prelude

### 2.6 Dependent types — length-indexed Vec<T, n>
- [x] **Parser** — integer literals accepted in type argument position (`Vec<Int, 3>`); stored as `GenericType("$nat:3")` in `ParameterizedType`
- [x] **Parser** — nat variables (`n`, `m`) and arithmetic (`m+n`) accepted in type arg position for function signatures
- [x] **Type checker** — `Vec<T, n>` is structurally equivalent to `Array<T>` at runtime; length checked at var-decl site against array literal count
- [x] **Vec<T,n> ↔ Array<T> assignability** — `isAssignable` treats Vec<T,n> as Array<T> for structural checks
- [x] **Nat unification at call sites** — `inferFunctionCall` unifies nat variables across Vec parameters; reports error when same variable bound to conflicting lengths
- [x] **`lib/Vec.first`** — `head<T>(Vec<T,1>)`, `tail<T,n>(Vec<T,n>)`, `singleton<T> -> Vec<T,1>`, `vecConcat<T,m,n>(Vec<T,m>, Vec<T,n>) -> Vec<T,m+n>`

### 2.7 Totality checking
- [x] **`total function` keyword** — contextual keyword parsed without grammar changes; sets `isTotal_` flag on `FunctionDecl`
- [x] **Exhaustiveness for ADTs** — reports all missing constructors (not just first)
- [x] **Exhaustiveness for Bool** — detects missing `true` / `false` cases; IR generator also recognizes `true`+`false` coverage as exhaustive
- [x] **Structural termination** — for `total function`, verifies at least one recursive call passes a value extracted from a pattern-match of a parameter; reports error otherwise
- [x] **Leading `|` in match arms** — parser now accepts optional `|` before each match case (ML/Haskell style)

### 2.8 Macro system (v0.6.0)
- [ ] **Cross-module macros** — macros defined in an imported module (e.g. `first-serde`) usable in user code; currently all macros must be defined in the same file. Fix: module resolver feeds macro definitions across `import` boundaries.
- [ ] **Attribute-style `@derive` syntax** — `@derive(ToJson, FromJson)` above a type declaration passes the full type AST to the named macros; currently macros are expression-level only. Requires parser change to accept decorator-style annotations on `type` declarations.
- [ ] **`SNode` tag documentation + type declaration nodes** — document the `SNode` tag names the macro expander emits for `type`, `record field`, `ADT variant`, `function`, `interaction` declarations so macro authors can introspect them. Verify `Syntax` already carries field names and types (needed by `@derive`).
- [ ] **Hygienic macro names (auto-gensym)** *(partial)* — generated identifiers inside macro bodies should not capture outer names; complete the gensym pass in `macro_expander.cpp`.
- [ ] **Macros inside `interaction` bodies** — currently rejected; allow macro expansion inside effectful contexts.

---

## 3. Standard Library

### 3.1 Array.first ✓
- [x] `map<T, U>(arr: Array<T>, f: function(T) -> U) -> Array<U>`
- [x] `flatMap<T, U>(arr: Array<T>, f: function(T) -> Array<U>) -> Array<U>`
- [x] `find<T>(arr: Array<T>, p: function(T) -> Bool) -> Option<T>`
- [x] `any<T>(arr: Array<T>, p: function(T) -> Bool) -> Bool`
- [x] `all<T>(arr: Array<T>, p: function(T) -> Bool) -> Bool`
- [x] `zip<T, U>(a: Array<T>, b: Array<U>) -> Array<{ first: T, second: U }>`
- [x] `concat<T>(a: Array<T>, b: Array<T>) -> Array<T>`
- [x] `take<T>(arr: Array<T>, n: Int) -> Array<T>`
- [x] `drop<T>(arr: Array<T>, n: Int) -> Array<T>`
- [x] `reverse<T>(arr: Array<T>) -> Array<T>`
- [x] `sortBy<T>(arr: Array<T>, cmp: function(T, T) -> Int) -> Array<T>`
- [x] `indexOf<T : Eq>(arr: Array<T>, val: T) -> Option<Int>`

### 3.2 Strings.first ✓ (renamed from String.first; `String` is a reserved type keyword)
- [x] `split(s: String, sep: String) -> Array<String>`
- [x] `trim(s: String) -> String`, `trimLeft`, `trimRight`
- [x] `startsWith(s: String, prefix: String) -> Bool`
- [x] `endsWith(s: String, suffix: String) -> Bool`
- [x] `indexOf(s: String, sub: String) -> Option<Int>`
- [x] `substring(s: String, start: Int, end: Int) -> String`
- [x] `toUpper(s: String) -> String`, `toLower`
- [x] `replace(s: String, from: String, to: String) -> String`
- [x] `joinWith(parts: Array<String>, sep: String) -> String` (renamed; `join` is a reserved keyword)
- [x] `length(s: String) -> Int` (code point count, not byte count)
- [x] `lines(s: String) -> Array<String>`

### 3.3 Stdio.first ✓
- [x] `readLine() -> String` (interaction)
- [x] `readInt() -> Int` (interaction)
- [x] `readFloat() -> Float` (interaction)
- [x] `eprintln(s: String) -> Unit` (interaction; write to stderr)

### 3.4 IO.first ✓ (file I/O, interaction-only)
- [x] `readFile(path: String) -> String`
- [x] `writeFile(path: String, content: String) -> Unit`
- [x] `appendFile(path: String, content: String) -> Unit`
- [x] `fileExists(path: String) -> Bool`
- [x] `deleteFile(path: String) -> Unit`
- [x] `listDir(path: String) -> Array<String>`

### 3.5 OS.first ✓
- [x] `getArgs() -> Array<String>` (interaction)
- [x] `getEnv(key: String) -> String` (interaction)
- [x] `exitProgram(code: Int) -> Unit` (interaction)

### 3.6 Json.first
- [x] `parseJson(s: String) -> JsonHandle` (opaque handle backed by C recursive-descent parser)
- [x] `toJson(v: JsonHandle) -> String`, `formatJson(v: JsonHandle) -> String` (compact + pretty-print)
- [x] Constructor functions: `jsonNull`, `jsonBool`, `jsonNum`, `jsonStr`
- [x] Predicates: `isNull`, `isBool`, `isNum`, `isStr`, `isArray`, `isObject`
- [x] Accessors: `getBool`, `getNum`, `getStr`, `getField`, `getArray`, `getKeys`
- [x] `JsonValue` recursive ADT — `JsonNull | JsonBool(Bool) | JsonNumber(Float) | JsonString(String) | JsonArray(Array<JsonValue>) | JsonObject(Array<{ key: String, value: JsonValue }>)` — fixed by: (a) IR generator `convertingTypes_` guard breaks ADT cycles, (b) array literals now heap-allocated with 16-byte header so length survives ADT storage
- [x] `valueToJson(v: JsonValue) -> String` — pure-First recursive serializer (match + reduce over nested arrays)

### 3.8 Sql.first ✓ (new in v0.5.8)
- [x] `sqlOpen(path: String) -> Int` / `sqlClose(h: Int)` — open/close DB file or `":memory:"`
- [x] `sqlExec` / `sqlExecP` — execute statements; P variants bind `?` placeholders from pipe-separated param string
- [x] `sqlQuery` / `sqlQueryP` — query rows; result is `"col|col\ncol|col"` raw string
- [x] `sqlLastRowId`, `sqlError`, `sqlStrToInt` — row id, error message, string→Int
- [x] `sqlRowCount(raw)` / `sqlCellAt(raw, i, j)` — C-side row/cell parsing helpers
- [x] `rowCount`, `cell`, `cellInt`, `joinP` — First-side convenience wrappers
- [x] C wrapper: `lib/sql_wrap.c` (compile with `clang -c lib/sql_wrap.c -o lib/sql_wrap.c.o`; link with `--link-lib sqlite3`)
- Note: all interactions must carry `export` keyword for String-returning FFI to generate correct LLVM `ptr` type (without it, falls through to `i64` placeholder → corrupted String returns)

### 3.7 HashMap.first
- [x] String-keyed HashMap backed by `std::unordered_map<std::string, int64_t>` in C runtime
- [x] Int-keyed HashMap backed by `std::unordered_map<int64_t, int64_t>` in C runtime
- [x] `newMap`, `mapInsert`, `mapGet`, `mapContains`, `mapRemove`, `mapSize`, `mapKeys` — dispatch to string or int variant based on key LLVM type at call site
- [x] `HashMap<String, V>` and `HashMap<Int, V>` type annotations supported

---

## 4. HTTP & Networking

### 4.1 Http.first (client)
- [x] `HttpHandle` opaque type; `get`, `post`, `request` interactions backed by `first_http_request`
- [x] `respStatus`, `respBody`, `respHeadersJson`, `ok` accessors
- [x] Wired to `first_http_request` (POSIX socket-based HTTP/1.1 client in stdlib.cpp)
- Note: `http_via_socket` stub still returns nullptr; `first_http_request` is the real implementation

### 4.2 HttpServer.first (server)
- [x] `ServerHandle`/`ReqHandle` opaque types
- [x] `create`, `onGet`, `onPost`, `listen`, `close` interactions; request accessors `reqMethod`, `reqPath`, `reqBody`, `reqParamsJson`, `reqHeadersJson`
- [x] Backed by existing socket accept loop in stdlib.cpp (`first_http_server_*`)

### 4.3 Net.first (TCP)
- [x] `TcpStream`, `TcpListener` opaque types
- [x] `connect`, `sendStr`, `recvStr`, `closeStream`, `bindListen`, `acceptConn` interactions
- [x] `first_socket_listen` and `first_socket_accept` added to stdlib.cpp; wires to existing POSIX socket helpers

---

## 5. Package Manager (`fir`)

### 5.1 `fir.json` schema additions
- [x] `version`, `description`, `author`, `license` fields — `fir init` generates full schema
- [x] `dependencies: { "pkg": "^1.0.0" }` map — read/written by `fir add`, `fir remove`, `fir install`
- [x] Validate schema on `fir build` (parse errors printed; full JSON-schema validation deferred)

### 5.2 New `fir` commands
- [x] `fir add <name>[@version]` — queries registry, caches to `~/.fir/cache/`, updates `fir.json` + `fir.lock`; graceful fallback when registry unreachable
- [x] `fir install` — reads `fir.json` deps, resolves versions from lock/registry, downloads missing packages
- [x] `fir remove <name>` — removes from `fir.json` and `fir.lock`
- [x] `fir update [name]` — re-queries registry for latest compatible version, rewrites `fir.lock`
- [x] `fir publish` — creates tarball (excludes build/.fir/.git), POSTs to registry with Bearer token (`FIR_TOKEN` or `~/.fir/token`)
- [x] `fir test` — compiles and runs every `tests/*.first` file, reports pass/fail

### 5.3 Lock file
- [x] `fir.lock` — JSON with `lockfileVersion`, `packages` map (`version`, `resolved`, `integrity`)
- [x] Semver resolver — `^`, `~`, exact, `latest`/`*` patterns implemented in bash

### 5.4 Local cache
- [x] `~/.fir/cache/<name>/<version>/` — tarballs extracted here on `fir add`/`fir install`
- [x] Build extends `FIRST_LIB_PATH` with all cached dep directories automatically

### 5.5 Registry (minimal)
- [x] `tools/registry/src/main.first` — First server skeleton (GET /health, /pkg/:name/latest, /pkg/:name/:version, POST /publish) using HttpServer module; compiles and passes typecheck
- [x] `tools/registry/fir.json` — registry project manifest
- [ ] Live registry deployment at `registry.firstlang.dev` (infrastructure work, out of scope for compiler repo)
- [ ] Package tarball: pre-built static lib per platform (macOS arm64, Linux x86_64) — deferred

---

## 6. `first-serde` Package (new)

Serde-style JSON serialization/deserialization for First. Pure First, no new C.
Depends on: `floatToInt` compiler fix (blocker), `Json` stdlib.

### 6.1 Design

Two interfaces, mirroring Rust's `Serialize`/`Deserialize`:

```first
interface ToJson<T> {
    function encode(v: T) -> String;
}

interface FromJson<T> {
    interaction decode(h: Int) -> Option<T>;   -- h = JsonHandle from parseJson
}
```

### 6.2 What maps from Serde

| Serde concept | First equivalent | Status |
|---------------|-----------------|--------|
| `Serialize` trait | `ToJson<T>` interface | ✅ buildable |
| `Deserialize` trait | `FromJson<T>` interface | ✅ buildable |
| Primitive impls (`i64`, `str`, `bool`, `f64`) | `Int`, `String`, `Bool`, `Float` instances | ✅ buildable |
| Struct/record impls | manual `instance ToJson<MyRecord>` / `instance FromJson<MyRecord>` | ✅ buildable (manual) |
| Enum/ADT impls | match on `"type"` field; tagged JSON `{"type":"Foo","value":...}` | ✅ buildable (manual) |
| `Option<T>` impl | `None` → `null`, `Some(v)` → `v` | ✅ buildable |
| `Array<T>` impl | JSON array; `reduce` to encode, `filter`/loop to decode | ✅ buildable |
| `#[derive(Serialize, Deserialize)]` | ❌ no macro field-inspection yet | ❌ not yet |
| Multiple formats (TOML, YAML…) | ❌ would need HKT Serializer/Deserializer abstraction | ❌ deferred |
| Field rename / skip / flatten attrs | ❌ no attribute macros | ❌ deferred |
| `serde_with` custom field codecs | manually pass a codec record | ⚠️ verbose but possible |

### 6.3 Monadic pipeline

`andThen` has a linker bug for generic types; use local monomorphic wrappers or `match`:

```first
match decode(parseJson(body)) {
    Some(u) => create(store, u.id, u.name, u.email),   -- refinements checked here
    None    => println("decode failed")
}
```

Once `andThen` linker bug is fixed, full monadic chaining works:
```first
parseJson(body) |> decode<User> |> andThen(fn u -> create(store, u))
```

### 6.4 Refinement integration

Decoder returns plain `Option<{ id: Float, name: String, ... }>`.
Refinement predicates (`{{ n: Int where n > 0 }}`) are discharged at the **CRUD call site**,
not inside the decoder — same separation as Rust's `serde` + `validator`.
When `floatToInt` exists, `id: Int` fields decode cleanly.

### 6.5 Package structure

```
first-serde/
  fir.json
  lib/Encode.first   -- ToJson interface + Int/Float/Bool/String/Option/Array instances
  lib/Decode.first   -- FromJson interface + primitives + decodeField/decodeOptField helpers
  lib/Codec.first    -- re-exports both; convenience import
  tests/codec_test.first
```

### 6.6 Blockers before building

- [ ] `floatToInt` in Prelude (required for `Int` field decoding)
- [ ] `boolToString` in Prelude (required for `Bool` encoding)
- [ ] `andThen` linker fix (optional — `match` workaround exists)

---

## 7. Soundness & Usability Hardening

Priorities from external design review (2026-12-06), ordered by impact:

### 7.1 `@[total]` enforcement in theorem/proof contexts *(priority 1)*
- [ ] **`@[total]` annotation** — attribute syntax `@[total]` as an alias for `total function`; functions in theorem scope should require it
- [ ] **Theorem-scope totality check** — when a `theorem` or `proof` block calls a function, emit a compiler warning (or error under `--strict`) if that function is not marked `@[total]` or `total function`
- [ ] **Introductory examples use `total function`** — update Chapter 19 factorial and Chapter 24 examples to use `total function factorial(n: Nat)`

### 7.2 Z3 counterexample presentation *(priority 2)*
- [x] **Counterexample output** — Z3 model printed in error when predicate is violated *(done v0.5.x)*
- [ ] **Human-readable formatting** — raw Z3 model output (`(define-fun n () Int 42)`) should be reformatted to `counterexample: n = 42` in the error message; cleaner than the current SMT-lib dump

### 7.3 `ArrayBuf` / concurrency banned in `function` and theorem scope *(priority 3)*
- [ ] **`ArrayBuf` in `function` body → compile error** — `ArrayBuf` is a mutable buffer; it must be restricted to `interaction` bodies only; currently a convention, not enforced
- [ ] **Channel / goroutine in `function` body → compile error** — `channel()`, `send()`, `recv()`, `go { }` already require `interaction` by purity tracking; verify this is enforced at the type-checker level, not just runtime
- [ ] **Both banned in theorem/proof blocks** — `theorem` and `proof` are implicitly pure; explicitly reject any `interaction` call, `ArrayBuf`, or concurrency primitive inside them

### 7.4 Book: move totality earlier in Part II *(priority 4)*
- [ ] **Reorder Chapter 24 → Chapter 17 or 18** — totality is foundational to proof soundness, not an advanced topic; it should appear immediately after the first theorem-proving chapter, not at the end of the book

### 7.5 Type-system error stratification *(priority 5 — longer-term)*
- [ ] **Label the subsystem in every error** — errors from Z3 (refinement), HM unifier (generic inference), dependent type checker (Vec/Fin), and tactic engine (proof failure) should each carry a prefix like `[refinement]`, `[inference]`, `[dependent]`, `[tactic]` so users know which part of the type system to debug
- [ ] **Distinguish solver timeout from proof failure** — a Z3 timeout (`unknown`) should say "SMT solver timed out — try simplifying the predicate" rather than showing a generic type error

---

## 8. CMake / Build

- [x] Homebrew formula passes `-DLLVM_DIR` explicitly via `Formula["llvm"].opt_lib` — CMakeLists.txt foreach probe retained for manual builds with a clarifying comment
- [x] GitHub Actions CI — `.github/workflows/ci.yml` builds and tests on `macos-latest` (arm64) and `ubuntu-22.04` (x86_64) on every push/PR to `main`; Linux uses LLVM 15 from apt.llvm.org + libantlr4-runtime-dev + antlr4-tools pip 4.9.3
- [x] `fir.json` at repo root for compiler metadata; `fir build` now warns and exits on CMake projects pointing users to cmake directly
