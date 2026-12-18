# Compiler Verification Roadmap

**Goal:** CompCert-style correctness for the First compiler, treating LLVM as a trusted backend.

**Assumption:** LLVM is trusted. Verification stops at the boundary where First IR is handed to LLVM. This is the same pragmatic boundary CompCert draws at the assembler level.

**Pipeline to verify:**

```
First source → Typed AST → First IR → [LLVM — trusted]
     ^               ^           ^
  Phase 1         Phase 2     Phase 3
```

---

## Phase 1 — Formalize the type system (3–6 months)

Define the typing judgment `Γ ⊢ e : τ` in Lean 4 for a *core subset* of First:
- `function` declarations (pure, no effects)
- Basic types: `Int`, `Float`, `Bool`, `String`, `Array<T>`, `Option<T>`
- Refinement types: `{x: T | P}` where `P` is a Z3-decidable predicate
- `theorem` / `proof` blocks
- `Nat` as `{n: Int | n >= 0}` (derived, not primitive)

**Exclude from Phase 1:** HKT, type classes, dependent types (`Vec<T,n>`), tactics, macros, channels, `ArrayBuf`.

**Theorems to prove:**

| Theorem | Statement |
|---|---|
| Progress | A well-typed closed expression is either a value or can step |
| Preservation | If `Γ ⊢ e : τ` and `e → e'`, then `Γ ⊢ e' : τ` |
| Refinement soundness | If `Γ ⊢ e : {x: T | P}` then `P[x := ⟦e⟧]` holds in the model |
| Proof irrelevance | Two proofs of the same proposition are observationally equal |

**Tool:** Lean 4. Its syntax is close to First's own proof system; the team already knows it.

**Deliverable:** A Lean 4 development in `verification/TypeSystem.lean` that mechanically checks the core typing rules and the four theorems above.

---

## Phase 2 — Type checker validator (2–3 months)

Connect the Phase 1 formalism to the actual `firstc` type checker without modifying the compiler.

`firstc` already builds a typed AST internally. The validator is a separate tool that:
1. Reads the typed AST (serialized from the compiler)
2. Re-checks every node against the Phase 1 formal rules
3. Passes or emits a counterexample

This is *translation validation* applied to the type-checking phase. If the validator passes on a program, there is evidence the compiler produced a correct typing derivation for that program.

**Deliverable:** `tools/tc-validator/` — a standalone First or C++ binary that accepts a serialized typed AST and validates it against the formal rules.

---

## Phase 3 — IR lowering simulation (6–12 months)

Define small-step operational semantics for:
- **First IR** — the intermediate representation `firstc` emits before handing off to LLVM
- **The LLVM IR subset First uses** — arithmetic, function calls, conditionals, memory loads/stores, stack allocation

Prove the lowering pass (First IR → LLVM IR) is a **forward simulation**:

> For every step `s → s'` in the First IR semantics, the compiled LLVM code makes corresponding steps that reach a state related to `s'` by the simulation relation.

**Start with the core fragment only:**
- Integer arithmetic, boolean expressions, conditionals
- Function calls and returns (no closures yet)
- Let bindings

**Extend incrementally:**
- Closures and higher-order functions
- ADT construction and pattern matching
- Array allocation and indexing

**On LLVM semantics:** Rather than targeting Vellvm (incomplete) or the official LLVM LangRef (informal), define a small operational model of the specific LLVM IR subset `firstc` emits. This is bounded and tractable. It is not a general LLVM correctness proof — just a model of what First actually generates.

**Deliverable:** `verification/IRLowering.lean` — the simulation proof for the core fragment, with a clear statement of what is and is not covered.

---

## Phase 4 — Refinement type soundness end-to-end (3–6 months)

Close the loop from source-level guarantee to compiled code.

**Target theorem:**

> If `firstc` accepts a call `f(e)` where the parameter has type `{x: T | P}`, then in every execution of the compiled binary, either `P[x := v]` holds for the runtime value `v`, or the program was rejected at compile time by the Z3 discharge step.

This requires connecting Phase 1 (refinement soundness in the type system) through Phase 3 (the IR preserves values) to produce an end-to-end statement about the binary.

**Deliverable:** `verification/RefinementEndToEnd.lean` — the composed theorem citing Phase 1 and Phase 3 results.

---

## What is explicitly out of scope

| Feature | Reason excluded |
|---|---|
| LLVM correctness | Treated as trusted backend |
| Tactic engine soundness | Requires a proof-relevant kernel (CIC); separate multi-year effort |
| Dependent types (`Vec<T,n>`) | Deferred to after Phase 1 core is solid |
| HKT / type classes | Deferred |
| Channels / concurrency | Deferred |
| `ArrayBuf` / mutable memory | Deferred |
| Macros | Out of scope; macros expand before type checking |

---

## Directory layout

```
verification/
  TypeSystem.lean        — Phase 1: core type system formalization
  IRLowering.lean        — Phase 3: First IR → LLVM IR simulation
  RefinementEndToEnd.lean — Phase 4: end-to-end refinement soundness
  README.md              — how to build and check the Lean proofs

tools/
  tc-validator/          — Phase 2: type checker validator binary
```

---

## Connection to First's self-hosting goal

Long-term, once First can compile itself, the invariants in Phases 1–4 could be re-expressed as First theorems rather than Lean 4 theorems. The self-hosting branch (`first-on-first`) is the natural home for this. The Lean 4 formalization in Phases 1–4 serves as the ground truth until that is feasible.

---

## Suggested start

**Phase 1, refinement soundness only.** Formalize the Z3 discharge judgment `Γ, Z3 ⊢ e satisfies P` and prove it sound with respect to a simple denotational semantics for `Int` predicates. This is self-contained (no progress/preservation needed), directly answers the external reviewer's soundness concern, and is completable in a few weeks of focused work.
