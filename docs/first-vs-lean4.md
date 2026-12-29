# First vs Lean 4 — A Comparison

Both First and Lean 4 are functional languages with dependent types and built-in theorem provers. They share a common design philosophy but have very different priorities, audiences, and trade-offs.

---

## At a glance

| Dimension | First | Lean 4 |
|-----------|-------|--------|
| Primary goal | Systems programming + embedded proofs | Mathematical formalization |
| Compilation | LLVM → native binary | LLVM → native binary |
| Proof irrelevance | Yes — all proofs erase to `i64 1` | No — proofs are first-class values |
| Type universe | Simple (Type/Prop, no universe levels in user code) | Stratified `Sort u` / `Prop` / `Type u` hierarchy |
| Effect system | `function` (pure) vs `interaction` (effects); **effect rows** (`interaction<IO>`) + **effect handlers** (`Handler<E>`, `withHandler`) | Monadic IO; `do`-notation |
| Package manager | `fir` (registry, FFI via `linkLibs`/`cSources`) | `lake` |
| Stdlib | `lib/` modules (Nat, Int, Real, …) | `Mathlib4` (100k+ theorems) |
| Metaprogramming | ✅ `macro`/`quote`/`$` written in First | Full macro/elaborator system in Lean 4 itself |
| Syntax | C-like braces; `function`/`interaction`; `match` | ML-like; `def`/`theorem`; `match` |
| Target audience | Software engineers adding formal proofs to code | Mathematicians, proof engineers |

---

## Syntax comparison

### Functions

```first
// First
function add(x: Int, y: Int) -> Int {
    return x + y;
}
```

```lean
-- Lean 4
def add (x y : Int) : Int :=
  x + y
```

First uses C-style braces and explicit `return`. Lean uses indentation and `:=`.

### Side-effecting code

```first
// First — interactions can do I/O
interaction main() -> Unit {
    println("Hello, world!");
}
```

```lean
-- Lean 4 — IO monad with do-notation
def main : IO Unit := do
  IO.println "Hello, world!"
```

First has a dedicated `interaction` keyword that makes the function/effect split syntactically explicit. Lean uses the standard `IO` monad and `do`-notation. First's approach is more visible for programmers new to functional programming; Lean's is more consistent with the pure functional model.

**Monadic composition in First** works in both `function` and `interaction` declarations. `>>=`, `>>`, `<$>`, and `<*>` are allowed wherever their operands are well-typed — a chain over `Option<T>` inside a `function` is pure; a chain over I/O calls inside an `interaction` is effectful. The `>>` operator desugars to `bind(a, function(_) { return b; })`, deferring `b` so short-circuiting monads (Option, Result) never evaluate the right side when the left fails. Prelude ships `bind`/`fmap`/`apply` overloads for both `Option<T>` and `Result<T,E>`, so both types work with `>>=`, `<$>`, and `<*>` without user-defined implementations.

| Property | First | Lean 4 |
|----------|-------|--------|
| Effect boundary | `function` vs `interaction` keyword | `IO` monad type |
| Monadic ops in pure context | ✅ allowed for `Option`, `Result`, etc. | ✅ always (no restriction) |
| `>>=` for `Result<T,E>` | ✅ via Prelude `bind` overload | ✅ |
| Auto-lift pure function into interaction | ✅ call site composes naturally | ✅ via `pure` / `return` |
| `>>` evaluation order | ✅ deferred (RHS wrapped in thunk) | ✅ deferred (do-notation lambda) |
| `Interaction<T>` first-class deferred computations | ✅ free monad + trampoline (`lib/Interaction.first`) | ✅ `IO` monad is first-class |
| Stack-safe deeply recursive effects | ✅ trampoline in `runInteraction` | ✅ via stack frames / `IO` |
| `mapInteraction` / HOF over interaction arrays | ⚠️ manual loop required (generic array indexing pending) | ✅ via `IO.forM` |

### Pattern matching

```first
// First
match opt {
    Some(x) => x,
    None    => 0
}
```

```lean
-- Lean 4
match opt with
| some x => x
| none   => 0
```

Structurally identical. First uses `=>` and comma-separated cases; Lean uses `|` and newlines.

### Theorems

```first
// First
theorem add_comm(a: Int, b: Int) -> Eq(a + b, b + a) by {
    ring;
}
```

```lean
-- Lean 4
theorem add_comm (a b : Int) : a + b = b + a := by
  ring
```

Both use `ring` for the same goal. The main differences:
- First writes `Eq(a, b)` for the proposition type; Lean writes `a = b` infix.
- First uses `by { ring; }` with braces; Lean uses `by\n  ring` with indentation.
- First's `ring` is a trusted oracle (always succeeds for ring identities); Lean 4's `ring` is a decision procedure with the same semantics.

---

## Type system

### Dependent types

Both languages have dependent types. In First the main forms are:

```first
// First — length-indexed vector
let v: Vec<Int, 3> = [1, 2, 3];

// Bounded index — Fin<n> is Int at runtime, constrained by the type system
let i: Fin<5> = 3;

// Pi type: nat variable n shared across Vec and Fin
function finSafe<T>(v: Vec<T, n>, i: Fin<n>) -> T {
  return v[i];
}

// Sigma type: dependent pair
let p = mkSigma(3, v);           // (n: Int) * Vec<Int, n>
let n = projFst(p);              // Int
let v2 = projSnd(p);             // Vec<Int, 3>

// Type-level normalization: Vec<T, n+0> == Vec<T, n>
function wrapPlusZero<T>(v: Vec<T, n+0>) -> Vec<T, n> { return v; }

// Dependent pattern matching: tail gets Vec<T, n-1>
function safeTail<T>(v: Vec<T, n>) -> Vec<T, n-1> {
  return match v {
    []    => [],
    [h|t] => t
  };
}

// Computational rfl: prove n+0 == n by reduction
theorem addZeroRight(n: Int) -> Eq(n + 0, n) by { rfl; }

// Dependent records: field types reference prior field values
type Frame = {
    length: Int,
    payload: Vec<Int, length>   // length is a value, not a type var
};
let f: Frame = { length: 3, payload: [1, 2, 3] };   // OK
// let bad: Frame = { length: 3, payload: [1, 2] }; // ERROR: Vec length 2 ≠ 3

// Indexed inductive types: nat parameter in user-defined ADT
type Vect<T, n: Int> =
    | Nil
    | Cons(T, Vect<T, n-1>);

function vtail<T>(v: Vect<T, n>) -> Vect<T, n-1> {
    return match v {
        Nil        => Nil,
        Cons(h, t) => t      // t gets type Vect<T, n-1>
    };
}
```

```lean
-- Lean 4 — same concepts
def v : Vector Int 3 := ⟨[1, 2, 3], rfl⟩
def i : Fin 5 := ⟨3, by decide⟩

def finSafe {n : Nat} (v : Vector T n) (i : Fin n) : T := v.get i

def safeTail {n : Nat} (v : Vector T (n + 1)) : Vector T n :=
  v.tail

theorem addZeroRight (n : Nat) : n + 0 = n := rfl
```

First's syntax is closer to generic types a programmer already knows (`Vec<T,n>`). Lean's is closer to mathematical notation. First's `Fin<n>` is a plain `Int` at runtime — no boxing. Seven core dependent-type features are fully implemented: Pi substitution, Sigma types, type-level normalization, dependent pattern matching, computational `rfl`, dependent records, and indexed inductive types.

### Refinement types

First has built-in refinement types. Lean 4 does not have them natively — you use subtypes `{x : T // P x}`.

```first
// First — refinement type
function safeDivide(a: Float, b: {x: Float | x != 0.0}) -> Float {
    return a / b;
}
```

```lean
-- Lean 4 — subtype (less ergonomic; no call-site check)
def safeDivide (a : Float) (b : {x : Float // x ≠ 0}) : Float :=
  a / b
```

First checks the refinement at call sites; Lean requires the caller to prove the subtype condition explicitly.

### Proof irrelevance

This is a fundamental design difference:

| | First | Lean 4 |
|--|-------|--------|
| Proof of `P` | Always `i64 1` at runtime | Actual proof term retained |
| Proof equality | All proofs of `P` are equal by definition | Propositional extensionality is an axiom |
| Proof-relevant code | Not possible | Possible (e.g., quotient types use the proof) |
| Overhead | Zero | Zero for `Prop`; nonzero for `Type` |

First's proof irrelevance is simpler and more radical: **you can never pattern-match on a proof** because there is nothing to match on. Lean 4 distinguishes `Prop` (proof-irrelevant) from `Type` (proof-relevant); you can write proof-relevant code in `Type`.

Consequence: First cannot represent quotient types or setoids directly. Lean 4 can.

### Type classes

Both languages have type classes (called "type classes" in Lean, "classes" in First):

```first
// First
class Show<A> {
    function show(A) -> String;
}

instance Show<Int> {
    function show(x: Int) -> String {
        return intToString(x);
    }
}

function display<A>[Show<A>](x: A) -> String {
    return show(x);
}
```

```lean
-- Lean 4
class Show (α : Type) where
  show : α → String

instance : Show Int where
  show x := toString x

def display [Show α] (x : α) : String :=
  Show.show x
```

The semantics are identical: compile-time instance resolution, no runtime cost. First uses `[Constraint<T>]` syntax; Lean uses `[inst : Class]` implicit parameter syntax. First's syntax is more explicit; Lean's integrates with the elaborator and supports default instances, instance priorities, and deriving.

### Universe polymorphism

First has a simple `Univ` kind for universe-polymorphic code. Lean 4 has a full stratified `Sort u` / `Type u` / `Prop` universe system with universe variables and universe inference. First's approach handles most practical cases; Lean 4's is necessary for Mathlib-scale formalization.

---

## Proof tactics

Both languages share many tactic names (a consequence of First borrowing from Lean 4's tactic language). Comparison:

| Tactic | First | Lean 4 |
|--------|-------|--------|
| `refl` / `rfl` | ✅ | ✅ |
| `ring` | ✅ | ✅ (via Mathlib) |
| `omega` | ✅ | ✅ (built-in Lean 4.3+) |
| `linarith` | ✅ | ✅ (via Mathlib) |
| `norm_num` | ✅ | ✅ (via Mathlib) |
| `simp` | ✅ | ✅ |
| `decide` | ✅ | ✅ |
| `exact` | ✅ | ✅ |
| `assumption` | ✅ | ✅ |
| `have` | ✅ | ✅ |
| `rw` / `rw_rev` | ✅ | ✅ (`rw [← h]`) |
| `induction` | ✅ | ✅ |
| `cases` | ✅ | ✅ |
| `calc` | ✅ | ✅ |
| `by_contra` | ✅ | ✅ |
| `push_neg` | ✅ | ✅ (via Mathlib) |
| `contrapose` | ✅ | ✅ (via Mathlib) |
| `specialize` | ✅ | ✅ |
| `obtain` | ✅ | ✅ |
| `use` | ✅ | ✅ |
| `symm` | ✅ | ✅ |
| `congr` | ✅ | ✅ |
| `exfalso` | ✅ | ✅ |
| `discriminate` | ✅ | ✅ |
| `injection` | ✅ | ✅ |
| `norm_cast` | ✅ | ✅ (via Mathlib) |
| `field_simp` | ✅ | ✅ (via Mathlib) |
| `tauto` | ✅ | ✅ (via Mathlib) |
| `try { t; }` | ✅ | ✅ (`try`) |
| `repeat { t; }` | ✅ | ✅ (`repeat`) |
| `first { t1; } \| { t2; }` | ✅ | ✅ (`first \| `) |
| `<;>` sequential combinator | ✅ | ✅ |
| `positivity` | ✅ | ✅ (via Mathlib) |
| `aesop` | ✅ | ✅ (via Mathlib) |
| `polyrith` | ✅ | ✅ (via Mathlib) |
| `fun_prop` | ✅ | ✅ (Lean 4.4+) |
| `gcongr` | ✅ | ✅ (via Mathlib) |
| User-defined tactics | ✅ (`tactic Name { ... }`) | ✅ (macros / `macro_rules`) |

**Key difference:** First's built-in tactics are hand-rolled oracles in `processTactic()`. User-defined tactics in First are named tactic sequences that resolve at type-check time (`tactic Name { body; }`). Lean 4's tactic extension system is a full macro/elaborator written in Lean itself — far more powerful. First's user-defined tactics cover the main use case (reusable tactic sequences, shareable via modules) without requiring a meta-language.

---

## Classical logic axioms

Both languages provide non-constructive axioms beyond the core type theory. In First, import `lib/Classical.first`:

| Axiom | First | Lean 4 |
|-------|-------|--------|
| Excluded middle | `classical_em<P>() -> Or<P, Not<P>>` | `Classical.em : ∀ p, p ∨ ¬p` |
| Double negation | `by_contradiction<P>(h: Not<Not<P>>) -> P` | `Classical.byContradiction` |
| Function extensionality | `funext<A,B>(f, g, h: function(A)->Bool) -> Eq(f, g)` | `funext : (∀ x, f x = g x) → f = g` |
| Propositional extensionality | `propext<P,Q>(h: Iff<P,Q>) -> Eq(P, Q)` | `propext : (p ↔ q) → p = q` |
| Choice | `classical_choice<A>(h: Nonempty<A>) -> A` | `Classical.choice` |

**Limitation:** First's `funext` takes `function(A)->Bool` as the pointwise-equality proof, because First lacks value-level `∀` as a type. Lean 4's `funext` takes `∀ x, f x = g x` — a dependent function type. The semantic intent is the same; First's encoding is less precise.

---

## Standard library

| Area | First (`lib/`) | Lean 4 (Mathlib) |
|------|----------------|------------------|
| Natural numbers | `Nat.first` (Peano) | `Nat` built-in |
| Integers | `Int.first` (axioms + ring lemmas) | `Int` with full Mathlib support |
| Rationals | `Rat.first` (MkRat, axioms) | `Rat` / `ℚ` |
| Reals | `Real.first` (opaque, field axioms) | `ℝ` via Cauchy/Dedekind |
| Complex | `Complex.first` (axioms) | `ℂ` |
| Vectors | `Vec.first` (length-indexed) | `Vector` / `Fin`-indexed |
| Lists | `List.first` | `List` |
| Sets | `Set.first` (Boolean-function sets) | `Set` / `Finset` |
| Bool | `Bool.first` (35 lemmas) | `Bool` with full set |
| Finite sets (Int) | `Finset.first` ✅ | `Finset` ✅ |
| Finite sets (generic) | ✅ (`GFinset.first`: `GSet<A>[Equal<A>]`) | `Finset` ✅ |
| Topology | ✅ (`Topology.first`: open balls, continuity axioms) | `Topology` ✅ |
| Analysis | ✅ (`Analysis.first`: limits, derivatives, integrals axiomatized) | `MeasureTheory`, `Analysis` ✅ |
| Measure theory | ✅ (`MeasureTheory.first`: measures, Lebesgue integral axiomatized) | `MeasureTheory` ✅ |
| Algebra hierarchy | ✅ (`Algebra.first`: Ring/Field/Ord) | `Mathlib.Algebra.*` ✅ |
| Number theory | ✅ (`NumberTheory.first`: GCD/primality) | `Mathlib.NumberTheory.*` ✅ |
| Standard tactics | ✅ (`Tactics.first`: auto, auto_arith, simp_ring, etc.) | Mathlib.Tactic ✅ |
| Category theory | ✅ (`CategoryTheory.first`: objects, morphisms, functors, NatTrans) | `Mathlib.CategoryTheory.*` ✅ |

Lean 4 / Mathlib is vastly larger (100k+ theorems). First's stdlib is a starting point covering the most common mathematical objects.

---

## Tooling

| Tool | First | Lean 4 |
|------|-------|--------|
| Package manager | `fir` (custom) | `lake` |
| Manifest format | `fir.json` | `lakefile.lean` / `lakefile.toml` |
| Dep registry | Git URLs only | Git URLs; Reservoir |
| LSP server | ✅ (`first-lsp`: diagnostics, hover, completion, go-to-def) | `lean4-lsp` ✅ |
| Formatter | ✅ (`firstc --format`) | `leanfmt` ✅ |
| Interactive proof state | 📋 Planned (hover shows types; full proof-state panel is future work) | VS Code Lean4 extension ✅ |
| Metaprogramming | ✅ (`macro name($x) -> Syntax { quote { ... } }`) | Full macro/elaborator ✅ |
| Compiler | `firstc` (C++/LLVM) | `lean` (Lean 4 itself / LLVM) |

**Most critical remaining gap:** Lean 4 has an excellent VS Code extension that shows proof state interactively as you type (goals, hypotheses, errors update live). First's LSP provides diagnostics, hover types, go-to-def, and completion, but does not yet show a live proof-state panel. This makes large proof development somewhat harder in First — you must recompile to see updated tactic goals.

---

## What First borrows from Lean 4

1. **Tactic names**: `ring`, `omega`, `simp`, `decide`, `exact`, `have`, `rw`, `induction`, `cases`, `calc`, `by_contra`, `push_neg`, `contrapose`, `specialize`, `obtain`, `use`, `symm`, `congr`, `exfalso`, `discriminate`, `injection`, `sorry`, `trivial`, `assumption`
2. **`theorem`/`axiom` declarations**: same keyword and structure
3. **`by { ... }` tactic blocks**: same syntax (braces instead of indentation)
4. **`@[simp]` attributes**: same mechanism, same name
5. **`Eq(a, b)` / `a = b` propositions**: same concept
6. **`forall`/`exists` quantifiers**: same concept, First uses keyword form
7. **Proof irrelevance for `Prop`**: same design decision
8. **Type class dispatch**: similar mechanism

---

## What First does differently

1. **Radical proof irrelevance**: there is no way to write proof-relevant code (no `Type`/`Prop` split in user code). Simpler but less powerful.
2. **C-like syntax**: `function`, `interaction`, braces, semicolons — familiar to programmers from C/Java/Go/Rust.
3. **Explicit effect split**: `function` vs `interaction` is a first-class syntactic distinction, not a monadic encoding.
4. **Refinement types**: `{x: T | predicate}` with call-site checking — Lean uses subtypes `{x : T // P x}` which require explicit proofs.
5. **`interaction` for effects**: instead of monadic `do`-notation, side-effecting code is a different declaration kind.
6. **Simpler universe system**: no universe variables in user code; `Univ` is an internal kind.
7. **`decreasing` termination annotation**: `total function f(n: Int) -> T { decreasing(n); ... }` — Lean 4 uses `termination_by n`. First's annotation is explicit and numeric; Lean 4's supports arbitrary `WellFoundedRelation` and automatic structural termination.
   Also accepts `@[total]` attribute syntax: `@[total] function f(n: Int) -> T { decreasing(n); ... }`. **Theorems may not call non-total recursive functions** — the type checker rejects any theorem whose signature or body calls a function that recurses without `@[total]` or `total function`; in Lean 4 this is enforced by the kernel's guardedness / totality checker.
8. **`fir` package manager**: JSON-based manifest, no DSL.
9. **User-defined tactics as tactic sequences**: `tactic Name { body; }` declarations that are exported/imported via the module system. Simpler than Lean 4's macro system but covers the main use case of reusable, community-extensible tactics.
10. **Compile-time macros written in First**: `macro name($x) -> Syntax { body }` declarations let users write compile-time code transformations in ordinary First. The `Syntax` ADT (`SAtom | SInt | SNode(tag, children) | …`) is a First type; `quote { }` / `$splice` are the quasiquote operators. Macros run before type-checking and splice back AST fragments. `export macro` makes macros available across module boundaries (cross-module macros). `@derive(Eq, Ord) type T = ...` is the Lean 4–style attribute syntax for deriving interfaces. `gensym(base)` in macro bodies generates fresh hygienic identifiers. Simpler than Lean 4's elaborator extension but covers syntactic macro use cases without requiring a meta-language.
11. **Identifier-based custom infix operators**: `infixl 65 append := listAppend` / `infixr 55 cons := listCons` register an identifier as an infix operator with numeric precedence (higher = tighter). Usage: `xs append ys`. Lean 4 supports arbitrary Unicode operator symbols; First uses plain identifiers as infix names (no symbol lexer extension needed).

---

## When to use First vs Lean 4

**Use First when:**
- You are a software engineer who wants to add formal proofs to systems code
- You want a language that compiles to fast native binaries with zero proof overhead
- You prefer C-like syntax over ML-like syntax
- You want the function/effect split to be enforced syntactically
- You are starting a new library and want refinement types for safety guarantees

**Use Lean 4 when:**
- You are formalizing mathematics at Mathlib scale
- You need proof-relevant code (quotient types, HITs)
- You need interactive proof state in an IDE
- You need metaprogramming to extend the tactic language
- You need the full Mathlib library (topology, analysis, category theory, number theory)

---

## Summary

First is a **programmer's proof assistant**: it prioritizes familiar syntax, a strict function/interaction split, and zero-cost proofs in native binaries. Lean 4 is a **mathematician's proof assistant**: it prioritizes expressive type theory, proof-relevance, universe polymorphism, and the enormous Mathlib ecosystem. First borrows Lean 4's tactic language and proof discipline, then embeds them in a language designed to be approachable for software engineers building real systems.

---

## Formal verification of First's semantics

`github.com/akkeshavan/first-self-verifier` is a Lean 4 mechanization of
First's pure `function` fragment.  It proves:

- **Preservation** (`preservation_fuel`): well-typed expressions evaluate to
  well-typed values for every type including `Vec<T,n>`.
- **Progress** (`progress_fuel`): well-typed closed expressions always evaluate
  to some value (never diverge under sufficient fuel).
- **Refinement soundness**: if `firstc` accepts `e : {x:Int | P}`, every
  evaluation yields a value satisfying `P`.

`Vec<T,n>` preservation and progress are now fully proved — covering
`tVecLit` (literal vectors) and `tVecIdx` (index access) — using a
`forall₂_to_vecHasTy` lemma and fuel-lifted `evalArgsFuel_mono`.

---

## Lean 4 parity gap tracker

| Feature | Status | Notes |
|---------|--------|-------|
| `funext`, `propext`, `Classical.em`, `Classical.choice` | ✅ Done | `lib/Classical.first`; funext uses `function(A)->Bool` encoding |
| Custom infix notation (`infixl`/`infixr`) | ✅ Done | Identifier-based: `infixl 65 append := f`; Pratt precedence among user ops |
| `decreasing` termination annotation docs | ✅ Done | `first-book/chapter-24-termination.md` |
| `@[total]` attribute syntax | ✅ Done | Synonym for `total function`; wires to same `isTotal()` flag |
| Theorems cannot call non-total recursive fns | ✅ Done | Type checker pre-scans for recursive-without-`@[total]`; rejects such calls in theorem signatures/bodies |
| Typeclass inheritance (`extends`) | ✅ Done | `class Monoid<A> extends Semigroup<A>` — parent methods required in instances; constraint satisfaction via parent chain |
| Universe consistency enforcement | ✅ Done | `Type N : Type (N+1)` enforced at call sites; `T: Type 0` rejects `Type 0` as argument (level 1 > 0) |
| `mutual theorem` blocks | ✅ Done | `mutual { theorem … theorem … }` flattened; two-pass checker handles cross-references |
| Proof kernel (CIC) | ✅ In progress | LCF-style checker in `src/proof/checker.cpp`; 8-constructor ProofTerm IR (FVar/BVar/Const/App/Lam/Pi/Let/Hole); 20+ kernel rules verified (Eq.refl, Eq.symm, Eq.trans, Or.elim, False.elim, Not.intro, Nat.rec, And.intro/left/right, Or.inl/inr, True.intro, absurd, Classical.byContra, specialize, rw, intro, assumption, have, exfalso); arithmetic/decision-procedure tactics (simp, ring, omega, etc.) remain oracle-trusted (Hole) |
| Quotient types | 🔭 Future | Needs proof-relevant code; blocked on proof kernel |
| Coinduction / `codata` | 🔭 Future | Needs productivity checker |
| Refinement ↔ theorem bridge | 🔭 Future | Auto-lift `{x:T | P}` proofs into `theorem` context |
