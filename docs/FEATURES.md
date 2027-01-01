# First Language — Feature Status

**Last updated:** 2027-01-01 (Verification Phase 1+2+3: `@[requires]`/`@[ensures]` on `function` and `State<S>` `interaction`; `--strict-specs` flag makes unverified obligations hard errors; `lib/State.first`)  
**Test suite:** passing (805/805 test cases; 68-check local regression suite across Mac + Ubuntu + Debian)  
**Compiler:** `firstc` v0.7.3 (LLVM backend)  
**Package manager:** `fir` v0.5.7

This document is the authoritative source of truth for what is implemented.
It is `.gitignore`d and must be updated whenever a new feature lands.

---

## Syntax and Core Language

| Feature | Status | Book chapter | Key tests |
|---------|--------|--------------|-----------|
| `function` pure functions | ✅ | Ch 2 | `function_with_params` |
| `interaction` side-effecting functions | ✅ | Ch 2 | `interaction_main` |
| `let` immutable bindings | ✅ | Ch 4 | `let_binding` |
| `var` / `let mut` mutable bindings | ✅ | Ch 5 | `interaction_mutable` |
| `return` statement | ✅ | Ch 2 | `return_stmt` |
| `if`/`else` expression (value-producing) | ✅ | Ch 5 | `if_expression` |
| `for`-`in` loop over range/array | ✅ | Ch 5 | test-suite/for-in/ |
| `loop { ... break; }` infinite loop with break | ✅ | Ch 5 (gap — see below) | `loop_break` |
| Range expressions `a..b`, `a..=b`, `a,b..c` | ✅ | Ch 5 | — |
| `match` expression with patterns | ✅ | Ch 6 | `match_option` |
| Record types `{ field: Type, ... }` | ✅ | Ch 6 | `type_record` |
| ADT / sum types `type T = A(T1) \| B(T2)` | ✅ | Ch 6 | `type_adt` |
| Record literals `{ field: expr, ... }` | ✅ | Ch 6 | `record_literal` |
| Field access `expr.field` | ✅ | Ch 6 | `record_field_access` |
| Constructor patterns | ✅ | Ch 6 | `constructor_expr` |
| Wildcard `_` patterns | ✅ | Ch 6 | `match_guards` |
| Nested patterns | ✅ | Ch 6 | `nested_match` |
| Lambda expressions | ✅ | Ch 7 | `lambda_expr` |
| `import "Module"` / `import * "Module"` | ✅ | Ch 3 | `import_prelude` |
| `export function/type/...` | ✅ | Ch 3 | `export_function` |
| `module ModuleName;` declaration | ✅ | Ch 3 | `module_decl` |
| `extern` function declarations | ✅ | — | `extern_decl` |
| `@[simp]` and other attributes | ✅ | Ch 20 | `attr_simp_basic` |
| Block expressions (last expr is value) | ✅ | Ch 5 | `block_expr` |
| `infixl N opName := func` / `infixr N opName := func` custom infix operators | ✅ | — | `custom_notation_infix` |
| `++` / `--` missing (use `+= 1`) | ❌ | — | — |
| Record update syntax `rec.{ field = val }` | ⚠️ Planned | Ch 6 note | — |
| String interpolation | ❌ | — | — |

---

## Basic Types

| Feature | Status | Book chapter | Key tests |
|---------|--------|--------------|-----------|
| `Int` (64-bit signed) | ✅ | Ch 4 | `literal_int` |
| `Float` (64-bit) | ✅ | Ch 4 | `literal_float` |
| `Bool` (`true`/`false`) | ✅ | Ch 4 | `literal_bool` |
| `Char` (UTF-32 scalar) | ✅ | Ch 4 | `literal_string` |
| `String` (UTF-8) | ✅ | Ch 4 | `literal_string` |
| `Unit` (no value) | ✅ | Ch 2 | — |
| `null` (typed null / empty list sentinel) | ✅ | Ch 7 | — |
| `Array<T>` | ✅ | Ch 10 | `array_literal` |
| `ArrayBuf<T>` (mutable buffer) | ✅ | App B | `arraybuf_in_function` (fail) |
| `HashMap<K,V>` | ✅ | stdlib | `hashmap_basic` |
| Arithmetic operators `+ - * / %` | ✅ | Ch 4 | `binary_int` |
| Comparison operators `== != < <= > >=` | ✅ | Ch 4 | `comparison_same_type` |
| Logical operators `&& \|\| !` | ✅ | Ch 4 | `logical_ops` |
| Monadic operators `>>= >> <$> <*>` in functions and interactions | ✅ | App C | — |
| `import * "Monad"` — `sequenceOption`, `mapMOption`, `forMOption`, `replicateMOption`, `whenOption`, `unlessOption`, `sequenceResult`, `mapMResult`, `forMResult` | ✅ | Ch 15 | `compliance_mapm_option_compiles` |
| `>>` defers RHS in a thunk (correct sequencing, no eager evaluation bug) | ✅ | App C | — |
| `bind`/`fmap`/`apply` free functions for `Option<T>` in Prelude | ✅ | App C | — |
| `bind`/`fmap`/`apply` overloads for `Result<T,E>` — `>>=` / `<$>` / `<*>` work for Result | ✅ | App C | — |
| Functional core / interaction shell composition pattern | ✅ | Ch 2 | — |
| `Interaction<T>` first-class deferred computations (free monad + trampoline) | ✅ | Ch 16 | — |
| `pureInteraction`, `bindInteraction`, `runInteraction` built-in generics | ✅ | Ch 16 | — |
| `printlnInteraction`, `readLineInteraction`, `noOpInteraction` stdlib primitives | ✅ | Ch 16 | — |
| `>>=` / `mapI` / `thenI` / `whenI` combinators in `lib/Interaction.first` | ✅ | Ch 16 | — |
| `intToString`, `floatToString` builtins | ✅ | Ch 4 | `int_to_string` |
| `regexMatches/Search/Replace/ReplaceAll/Extract` | ✅ | Ch 4 | — |
| `Char` builtins (`toInt`, `fromInt`, `isAlpha`, …) | ✅ | Ch 4 | `typesys_char_ops` |

---

## Type System

| Feature | Status | Book chapter | Key tests |
|---------|--------|--------------|-----------|
| Static typing with inference on `let`/`var` | ✅ | Ch 4 | `let_typed` |
| Generic functions `function f<T>(x: T) -> T` | ✅ | Ch 7 | `generic_identity` |
| Generic types `type List<T> = ...` | ✅ | Ch 7 | `type_generic` |
| Interface constraints `T : Eq` | ✅ | Ch 9 | `generic_constraint_eq` |
| `interface Name<T> { method: Type }` | ✅ | Ch 9 | `interface_simple` |
| `implementation Interface<Type> { m = fn; }` | ✅ | Ch 9 | `interface_impl_simple` |
| Standard interfaces: `ToString`, `Eq`, `Ord` | ✅ | Ch 9 | `interface_impl_simple` |
| `derive(ToString)` for record types | ✅ | Ch 9 | — |
| `@derive(Eq, Ord) type T = ...` attribute syntax | ✅ | Ch 9 | `derive_attribute` |
| Higher-kinded types `F<_>` in interfaces | ✅ | Ch 14 | `hkt_functor_option` |
| `class Name<T> { function sig; }` (type classes) | ✅ | Ch 22 | `typeclass_basic` |
| `instance Name<ConcreteType> { function impl; }` | ✅ | Ch 22 | `typeclass_basic` |
| `[Constraint<T>]` on generic functions | ✅ | Ch 22 | `typeclass_constraint` |
| `class Child<A> extends Parent<A>` typeclass inheritance | ✅ | Ch 22 | `typeclass_inherit` |
| Dependent types `Vec<T,n>`, `Fin<n>` | ✅ | Ch 12 | `vec_basic`, `vzip_same_len`, `dep_fin_subst` |
| Pi types — nat substitution generalised to all types | ✅ | Ch 12 | `dep_fin_subst` |
| Sigma / DPair types (`mkSigma`, `projFst`, `projSnd`) | ✅ | Ch 12 | `dep_sigma_pair` |
| Sigma destructuring `let (a, b) = pair` | ✅ | Ch 12 | `dep_sigma_let_destruct` |
| `typefun` accepts variable/expression nat args | ✅ | Ch 12 | `dep_typefun_expr_arg` |
| Dependent pattern matching `[h\|t]` — tail gets `Vec<T,n-1>` | ✅ | Ch 12 | `dep_match_refined` |
| Type-level normalization `Vec<T,n+0> = Vec<T,n>` | ✅ | Ch 12 | `dep_norm_expr` |
| Computational `rfl` for arithmetic (`n+0 = n`) | ✅ | Ch 17 | `dep_rfl_arith` |
| Dependent records — field types reference prior field values | ✅ | Ch 12 | `dep_record_basic` |
| Indexed inductive types `type T<A, n: Int>` — ADTs with nat params | ✅ | Ch 12 | `dep_indexed_adt` |
| Type-level functions `typefun Foo<n: Int> = SomeType<n>` | ✅ (experimental) | Ch 12 | `typefun_basic` |
| Refinement types `{x: T \| predicate}` | ✅ | Ch 13 | `refinement_valid` |
| `Nat` as refinement `{n: Int \| n >= 0}` | ✅ | Ch 13 | `refinement_nat` |
| Call-site refinement checking | ✅ | Ch 13 | `refinement_arg_valid` |
| Human-readable refinement error messages (value + predicate) | ✅ v0.7.5 | Ch 13 | — |
| Universe polymorphism (`Univ` kind) | ✅ | — | `univ_id` |
| Universe level consistency (`Type N : Type (N+1)`) | ✅ | — | `fail_univ_level_mismatch` |
| `Prop` sort (proof-irrelevant) | ✅ | Ch 16 | `prop_irrel` |
| Mutual recursion | ✅ | Ch 8 | `mutual_recursion` |
| `mutual { function/theorem/axiom ... }` block | ✅ | Ch 8 | `mutual_functions` |
| `total` annotation for termination checking | ✅ | — | `total_sum` |
| `@[total]` attribute (synonym for `total function`) | ✅ | — | `theorem_calls_total` |
| `@[requires(expr)]` precondition annotation on `function` | ✅ | — | `basic_spec`, `ensures_result` |
| `@[ensures(expr)]` postcondition annotation on `function` (`result` = return value) | ✅ | — | `basic_spec`, `ensures_result` |
| VCGenerator: generates `funcName__spec` sorry-bodied theorem + warning | ✅ | — | `basic_spec`, `ensures_result` |
| `@[requires]`/`@[ensures]` on `State<S>` `interaction` declarations | ✅ | — | `state_spec` |
| `old_state` / `state` in spec context (pre/post-state for State<S>) | ✅ | — | `state_spec` |
| `lib/State.first`: `State<S>` effect with `get`/`put`/`modify` | ✅ | — | `state_spec` |
| `--strict-specs` flag: unverified `__spec` obligations → hard error (CI/prod) | ✅ | — | — |
| Theorems may not call non-total recursive functions | ✅ | Ch 15 | `theorem_calls_total`, `fail_theorem_calls_nontotal` |
| Type-level integers in generics `Vec<T, 3>` | ✅ | Ch 12 | `vec_basic` |
| Generic type class auto-resolution in tactics | ⚠️ In progress | Ch 22 | — |
| Nested generics `Array<Array<T>>` / `>>` tokenization | ✅ | — | `array_nested` |
| HKT arity checking (arity mismatch error for `F<_>`) | ✅ | Ch 14 | `hkt_wrong_arity` |

---

## Proof System

| Feature | Status | Book chapter | Key tests |
|---------|--------|--------------|-----------|
| `theorem name(params) -> Prop by { ... }` | ✅ | Ch 16 | `theorem_basic` |
| `axiom name(params) -> Prop;` | ✅ | Ch 20 | `axiom_real` |
| `by { tactic; ... }` tactic blocks | ✅ | Ch 16 | `tactic_block_refl` |
| `Eq(a, b)` proposition type | ✅ | Ch 16 | `eq_type_parsing` |
| Proof irrelevance (all proofs emit `i64 1`) | ✅ | Ch 16 | `prop_irrel` |
| `@[simp]` simp lemma registry | ✅ | Ch 20 | `attr_simp_basic` |
| **Tier 1 tactics** | | | |
| `refl` / `rfl` — reflexivity | ✅ | Ch 17 | `tactic_refl`, `tactic_rfl` |
| `decide` — decidable propositions | ✅ | Ch 17 | `tactic_decide` |
| `trivial` — trivially true | ✅ | Ch 17 | `tactic_trivial` |
| `sorry` — placeholder (warning) | ✅ | Ch 20 | `tactic_sorry` |
| **Tier 2 — Arithmetic tactics** | | | |
| `ring` — polynomial ring identities | ✅ | Ch 17 | `tactic_ring` |
| `omega` — linear Int/Nat arithmetic | ✅ | Ch 17 | `tactic_omega` |
| `linarith` — linear Real/Float arithmetic | ✅ | Ch 17 | `tactic_linarith` |
| `norm_num` — numeric literal evaluation | ✅ | Ch 17 | `tactic_norm_num` |
| **Tier 3 — Automation tactics** | | | |
| `simp` — rewrite with simp database | ✅ | Ch 17 | `tactic_simp` |
| `simp only [h]` — targeted rewrite | ✅ | Ch 17 | `tactic_simp_only` |
| `simp [h]` — simp with extra lemmas | ✅ | Ch 17 | `tactic_simp_import` |
| `exact h` — close with exact proof term | ✅ | Ch 17 | `tactic_exact` |
| `assumption` — search context for goal | ✅ | Ch 17 | `tactic_assumption` |
| `have h : P by { ... }` — intermediate step | ✅ | Ch 17 | `tactic_have` |
| `rw [h]` — rewrite goal forward | ✅ | Ch 17 | `tactic_rw_rev` |
| `rw_rev [h]` — rewrite backward | ✅ | Ch 17 | `tactic_rw_rev` |
| `intro h` — introduce hypothesis | ✅ | Ch 18 | `tactic_intro` |
| **Tier 4 — Structural tactics** | | | |
| `induction x { case C => ... }` | ✅ | Ch 18 | `tactic_induction_nat` |
| `cases x { case C => ... }` | ✅ | Ch 18 | `tactic_obtain` (via obtain) |
| `obtain ⟨a, b⟩ := p` | ✅ | Ch 18 | `tactic_obtain` |
| `use val` — existential witness | ✅ | Ch 18 | `tactic_use` |
| `apply f` — apply a lemma | ✅ | — | — |
| `show P` — change goal form | ✅ | — | — |
| `split` — split conjunction | ✅ | — | — |
| `constructor` — provide constructor | ✅ | — | — |
| `left` / `right` — disjunction | ✅ | — | — |
| **Tier 5 — Classical logic tactics** | | | |
| `calc expr == ... by { ... }` | ✅ | Ch 18 | `tactic_calc` |
| `by_contra h` — proof by contradiction | ✅ | Ch 18 | `tactic_by_contra` |
| `push_neg` — push negations inward | ✅ | Ch 18 | `tactic_push_neg` |
| `contrapose` — switch to contrapositive | ✅ | Ch 18 | `tactic_contrapose` |
| `symm` — swap Eq sides | ✅ | Ch 18 | `tactic_symm` |
| `exfalso` — replace goal with False | ✅ | Ch 18 | `tactic_exfalso` |
| `congr` — congruence of function app | ✅ | Ch 18 | `tactic_congr` |
| `specialize h val` | ✅ | Ch 18 | `tactic_specialize` |
| `discriminate h` — distinct constructors | ✅ | Ch 18 | `tactic_discriminate` |
| `injection h` — constructor injectivity | ✅ | Ch 18 | `tactic_injection` |
| `absurd h1 h2` — explicit contradiction | ✅ | — | `tactic_absurd` |
| `norm_cast` — coercion normalization | ✅ | — | `tactic_norm_cast` |
| `field_simp` — clear denominators in field expressions | ✅ | — | `tactic_field_simp` |
| `tauto` — propositional tautology solver | ✅ | — | `tactic_tauto` |
| `positivity` — prove expr ≥ 0 / > 0 | ✅ | — | `tactic_positivity` |
| `aesop` — oracle proof search | ✅ | — | `tactic_aesop` |
| `polyrith` — polynomial arithmetic oracle (Groebner basis) | ✅ | — | `tactic_polyrith` |
| `fun_prop` — function property oracle (continuity, measurability) | ✅ | — | `tactic_fun_prop` |
| `gcongr` — generalized congruence oracle | ✅ | — | `tactic_gcongr` |
| **Tactic combinators** | | | |
| `try { t; }` — always succeeds | ✅ | — | `tactic_try` |
| `repeat { t; }` — repeat until failure | ✅ | — | `tactic_repeat` |
| `first { t1; } \| { t2; }` — try first, fall back | ✅ | — | `tactic_first` |
| `<;>` sequential combinator | ✅ | — | `tactic_seq` |
| **User-defined tactics** | | | |
| `tactic Name { body; }` top-level declaration | ✅ | Ch 22 | `user_tactic_basic` |
| `export tactic Name { ... }` — module-exportable | ✅ | Ch 22 | `user_tactic_compose` |
| Tactic name resolution at type-check time | ✅ | Ch 22 | — |
| Recursive / composed user tactics | ✅ | Ch 22 | `user_tactic_compose` |

---

## CIC Proof Kernel

An LCF-style proof kernel (`src/proof/checker.cpp`) that independently verifies assembled proof terms. Tactics emit CIC `ProofTerm` IR (8 constructors: FVar, BVar, Const, App, Lam, Pi, Let, Hole); the kernel re-checks structural correctness.

**Architecture:** `CheckResult {ok, error, holes}` — `holes > 0` means oracle-trusted sub-proofs (Z3 / incomplete elaboration, not an error); `ok = false` means a structural kernel violation.

| Rule / tactic | Kernel status | Notes |
|---|---|---|
| `refl` / `Eq.refl` | ✅ Fully checked | Rejects non-Eq goals; oracle when lhs≠rhs syntactically |
| `symm` / `Eq.symm` | ✅ Fully checked | Flips EqType; zero holes when arg type inferable |
| `Eq.trans` | ✅ Fully checked | Infers midpoint from args[0] or args[1] type |
| `Or.elim` (cases on Or) | ✅ Fully checked | Checks Or hypothesis + both branches |
| `False.elim` | ✅ Fully checked | Verifies arg has type False |
| `Not.intro` | ✅ Fully checked | Checks Lam body proves False under negated hyp |
| `Nat.rec` / `induction` | ✅ Fully checked | k typed as Nat; ih typed as motive(k); n-arg verified |
| `And.intro` / `constructor` | ✅ Fully checked | Both sub-proofs checked against And<P,Q> goal |
| `And.left` / `And.right` | ✅ Fully checked | Checks And hypothesis; validates extracted component |
| `Or.inl` / `Or.inr` | ✅ Fully checked | Sub-proof checked against respective Or component |
| `True.intro` | ✅ Fully checked | Rejects non-True goals |
| `Nat.succ_injective` | ✅ Fully checked | Verifies injected Eq aligns with goal |
| `absurd h1 h2` | ✅ Fully checked | Emits `App(App(Const("absurd"), FVar(h1)), FVar(h2))`; both sub-proofs verified |
| `exfalso` | ✅ Fully checked | Wraps proof body with `False.elim`; body verified against `False` |
| `by_contra hf` | ✅ Fully checked | Emits `Classical.byContra(Lam(hf, body))`; builds `¬goal` via `cloneType`, verifies body |
| `specialize h arg` | ✅ Fully checked | Typed Let binding with explicit annotation; FVar-App type threading |
| `Eq.mpr` / `rw` | ✅ Fully checked | Substitutes a→b in goal, checks rewritten sub-proof |
| `have h : T = val` | ✅ Fully checked | Typed Let with annotation; body in extended context |
| `intro h` / `Lam` | ✅ Fully checked | Checks body against return type in extended context |
| `assumption` / FVar | ✅ Fully checked | propsMatch against context type |
| `simp`, `ring`, `omega`, `linarith`, `norm_num` | ⚠️ Oracle (Hole) | Arithmetic/decision-procedure tactics trust Z3; `holes += 1` |
| `calc { ... }` | ⚠️ Oracle (Hole) | Each calc step generates a Hole; future: generate Eq.trans chain |
| `aesop`, `polyrith`, `tauto`, `gcongr`, etc. | ⚠️ Oracle (Hole) | External solvers — oracle-trusted |
| `sorry` | ⚠️ Oracle (no PT) | No proof term emitted; kernel skipped |
| `contrapose`, `push_neg` | ⚠️ Oracle (no PT) | Classical transformations; proof term not yet instrumented |
| User-defined / imported lemmas | ⚠️ Oracle | Env fallback: `success(args.size())` per arg |

**Infrastructure added (Phases 1–4):**
- `typeArena_`: arena in `ProofChecker` for constructed types (EqType flips, negated goals, etc.) — raw pointers safe for checker lifetime
- `tryInferType`: best-effort type inference from FVar context + App patterns (And.left, And.right, Eq.symm, FVar-App chains)
- `substInGoal`: substitutes a variable with an expression inside a type (used by Nat.rec motive)
- `cloneType`: shallow-clones proposition types (EqType shares Expr shared_ptrs; FunctionType/ParameterizedType deep-copied) — enables `¬P` construction in kernel
- `Classical.byContra` kernel rule: `(¬P → False) → P`

---

## Metaprogramming

| Feature | Status | Book chapter | Key tests |
|---------|--------|--------------|-----------|
| `macro name($p1, $p2) -> Syntax { body }` declaration | ✅ | — | `macro_basic` |
| `export macro` for module-level macros | ✅ | — | — |
| `quote { expr }` — lift AST to `Syntax` value | ✅ | — | `macro_basic` |
| `$name` unquote — splice a `Syntax` value back | ✅ | — | `macro_basic` |
| `Syntax` ADT — `SAtom \| SInt \| SStr \| SBool \| SList \| SNode` | ✅ | — | `macro_node` |
| Macro body interpreter runs before type-checking | ✅ | — | `macro_basic` |
| Pattern match on `Syntax` constructors in macro body | ✅ | — | `macro_node` |
| Builtin `Syntax` constructors / predicates / accessors | ✅ | — | — |
| Cross-module macros (`import * "Mod"` → exported macros visible) | ✅ | — | `macro_cross_module` |
| Hygienic `gensym(base)` builtin in macro bodies | ✅ | — | `macro_gensym` |
| Macros inside `interaction` bodies | ✅ | — | `macro_in_interaction` |
| `SNode` tag reference documented in `lib/Macro.first` | ✅ | — | — |

`lib/Macro.first` exports the `Syntax` ADT definition and a `SNode` tag reference.

---

## Algebraic Effect Rows (Phase 1)

| Feature | Status | Book ch. | Test tag |
|---|---|---|---|
| `effect Name { op(params) -> RetType; }` declaration | ✅ | 28 | `effect_declaration` |
| `interaction<IO> name(...)` — effect row annotation | ✅ | 28 | `effect_row_valid` |
| `interaction<IO, DB> name(...)` — multiple effects in row | ✅ | 28 | `multiple_effects_in_row` |
| Effect leak compile error when op not in declared row | ✅ | 28 | `effect_leak_caught` |
| Bare `interaction name(...)` remains unrestricted | ✅ | 28 | `bare_interaction_unrestricted` |
| `export effect` for module-level effect declarations | ✅ | 28 | — |

## Algebraic Effect Handlers (Phase 2)

| Feature | Status | Book ch. | Notes |
|---|---|---|---|
| `Handler<E>` structural record type derived from effect `E` | ✅ | 29 | Compiler auto-derives from effect decl |
| Build handler as plain record literal `{ op: function(...){} }` | ✅ | 29 | Standard First record syntax |
| Call handler field directly: `h.logMsg(...)` | ✅ | 29 | Record field method call |
| Explicit handler passing `function foo(h: Handler<E>, ...)` | ✅ | 29 | Pure function, fully testable |
| `withHandler(h, body)` — dynamic scoped injection | ✅ | 29 | Thread-local handler stack |
| Effect op dispatch inside `withHandler` body | ✅ | 29 | `first_effect_dispatch` runtime |
| Handler stacking — nest `withHandler` for multiple effects | ✅ | 29 | Stack searched top→bottom |

## Standard Library (`lib/`)

| Module | Status | Book chapter | Contents |
|--------|--------|--------------|----------|
| `Prelude` | ✅ | Ch 2 | ToString, Eq, Ord, Option |
| `Nat` | ✅ | Ch 21 | Nat type, add/mul/sub/pred/leq, theorems |
| `Int` | ✅ | Ch 21 | Ring axioms + proved lemmas |
| `Real` | ✅ | Ch 21 | Opaque Real, field/order axioms |
| `Rat` | ✅ | Ch 21 | MkRat(Int,Int), arithmetic, axioms |
| `Complex` | ✅ | Ch 21 | MkComplex(Float,Float), field axioms |
| `Bool` | ✅ | Ch 21 | 35+ proved theorems via `decide` |
| `Set` | ✅ | Ch 21 | Set<A> = MkSet(A→Bool), De Morgan axioms |
| `List` | ✅ | Ch 21 | Nil\|Cons, length/append/reverse/map/filter |
| `Vec` | ✅ | Ch 12 | Vec<T,n> length-indexed, vzip, head, replicate |
| `Fin` | ✅ | Ch 12 | Fin<n> bounded naturals, mkFin, safeIndex |
| `Eq` | ✅ | Ch 16 | Eq type and refl axiom |
| `Prop` | ✅ | Ch 16 | Prop, True, False, And, Or, Not |
| `Void` | ✅ | — | Empty type |
| `Classical` | ✅ | Ch 24 | `funext`, `propext`, `classical_em`, `classical_choice`, `double_neg_elim` |
| `DPair` | ✅ | Ch 12 | Dependent pair Sigma type |
| `Array` | ✅ | Ch 10 | arrayLength, arrayAppend, insertAt, deleteAt, filter, reduce, map, reverse |
| `Monad` | ✅ | Ch 15 | sequenceOption, mapMOption, forMOption, replicateMOption, whenOption, unlessOption, sequenceResult, mapMResult, forMResult |
| `Math` | ✅ | Ch 11 | sqrt, sin, cos, exp, log, abs, floor, ceil |
| `Date` | ✅ | Ch 11 | Date type, now, year/month/day accessors |
| `Strings` | ✅ | — | strLength, strSlice, strConcat, strUpper, etc |
| `IO` | ✅ | — | readLine, readFile, writeFile; safe variants readFileSafe/writeFileSafe/appendFileSafe/deleteFileSafe/listDirSafe returning Result<T,String> |
| `Stdio` | ✅ | — | print, println (re-exported by Prelude) |
| `OS` | ✅ | — | getEnv/getEnvSafe, setEnv, unsetEnv, homeDir, argv, exitProgram |
| `Path` | ✅ | Appendix I | Pure `function` exports (no I/O): basename, dirname, extension, stem, isAbsolute, pathJoin, pathNormalize |
| `FS` | ✅ | Appendix I | Filesystem with refined types: `type FileInfo = Int` (opaque handle), `type UnixMode = {{ m: Int where m >= 0 && m <= 511 }}`; `statFile`/`lstatFile` → `Result<FileInfo,String>`; `fileInfoSize`/`fileInfoModifiedAt`/`fileInfoAccessedAt` → `Nat`; `fileInfoPermissions` → `UnixMode`; `walkDirMaxDepth`/`truncateFile` take `Nat`; `setPermissions` takes `UnixMode`; full CRUD: makeDir, removeDir/All, walkDir, rename, copy, symlink, realPath, glob, createTemp* |
| `Json` | ✅ | App F | JSON ADT, parse, stringify |
| `Http` | ✅ | App E | HTTP client: get/post/put/deleteReq/patch, getSafe/postSafe, response accessors, respHeader |
| `HttpServer` | ✅ | App E | HTTP server interactions |
| `Net` | ✅ | App E | TCP/UDP with refined types: `type Port = {{ p: Int where p >= 1 && p <= 65535 }}`; all port params use `Port`; `setTimeout` takes `Nat`; channels, safe wrappers, DNS resolution |
| `HashMap` | ✅ | — | HashMap<K,V>, get/set/delete |
| `NatList` | ✅ | — | Nat-specific list utils |
| `Finset` (finite Int sets: ISEmpty/ISCons) | ✅ | — | `lib_finset` |
| `GFinset.first` generic finite sets `GSet<A>[Equal<A>]` | ✅ | — | `lib_gfinset` |
| `Algebra.first` (Ring/Field/Ord/Equal class hierarchy) | ✅ | Ch 22 | `lib_algebra` |
| `NumberTheory.first` (GCD, primality, axioms) | ✅ | Ch 23 | `lib_numtheory` |
| `Tactics.first` (auto, auto_arith, simp_ring, etc.) | ✅ | Ch 22 | `lib_tactics` |
| `Sql` | ✅ | App F | SQLite: open/close, exec, query, cell/rowCount helpers; C FFI via `sql_wrap.c` |

---

## Tooling

| Feature | Status | Book chapter | Notes |
|---------|--------|--------------|-------|
| `firstc <file.first>` compile + link | ✅ | Ch 1 | |
| `firstc -o <name>` output file | ✅ | Ch 15 | |
| `firstc -o <name>.ll` emit LLVM IR | ✅ | — | |
| `firstc -o <name>.o` object only | ✅ | — | |
| `firstc --eval "<code>"` REPL-like snippet | ✅ | — | Undocumented in book |
| `firstc --check "<decl>"` type-check only | ✅ | — | Undocumented in book |
| `firstc --lib-path <dir>` extra lib path | ✅ | Ch 15 | Repeatable |
| `firstc --link-lib <lib>` add `-l<lib>` to linker | ✅ | Ch 15 | FFI packages |
| `firstc --link-obj <path>` add extra .o to link step | ✅ | Ch 15 | FFI packages |
| `firstc --verbose` | ✅ | — | |
| `fir new <name>` create project | ✅ | Ch 1 | |
| `fir build` compile project | ✅ | Ch 15 | |
| `fir run` build + execute | ✅ | Ch 15 | |
| `fir add <dep>` add dependency to fir.json | ✅ | Ch 15 | |
| `fir install` clone/cache git deps, write lock | ✅ | Ch 15 | |
| `fir install <name>` install package from registry | ✅ | Ch 15 | akkeshavan/first-packages |
| `fir publish` create `.fpkg` bundle for sharing | ✅ | Ch 15 | darwin-arm64, linux-x86_64 |
| `fir publish --platform <p>` target platform | ✅ | Ch 15 | |
| `fir registry list` list all registry packages | ✅ | Ch 15 | |
| `fir.json` manifest (name, version, deps) | ✅ | Ch 15 | |
| `fir.json` `linkLibs` field — system libs for FFI | ✅ | Ch 15 | e.g. `["sqlite3"]` |
| `fir.json` `cSources` field — C files to compile | ✅ | Ch 15 | e.g. `["c/wrapper.c"]` |
| `first.lock` pinned commit lockfile | ✅ | Ch 15 | |
| Git dependencies `git: URL@tag` | ✅ | Ch 15 | |
| Local path dependencies `path: ../dir` | ✅ | Ch 15 | |
| Transitive dependency resolution (recursive) | ✅ | Ch 15 | |
| Dep cache at `~/.fir/cache/` | ✅ | Ch 15 | |
| `firstc --format` formatter | ✅ | — | |
| `first-lsp` LSP server v0.2.0 (diagnostics, hover, go-to-def, completion) | ✅ | — | Dynamic symbol index: Prelude always available; stdlib modules injected on import; fir-installed packages auto-discovered from `~/.fir/cache/` |
| VS Code extension v0.2.0 (bundles `first-lsp`) | ✅ | — | Grammar updated for `effect`, `withHandler`, `Handler`/`Result`/`Interaction` types, `Ok`/`Err`, `>>=`/`>>`/`<$>`/`<*>` operators, `@derive`/`@[...]` attributes |
| `firstc --ai-errors` AI-powered error explanations | ✅ | — | Anthropic/OpenAI/DeepSeek |
| `.firlib` compiled library format | 📋 Designed | — | meta.json + module.bc |
| Interactive proof state panel (LSP extension) | 📋 Planned | — | |
| Debugger | 📋 Planned | — | |

---

## Self-hosting kernel — `lib/Meta/` (branch: `first-on-first`)

The `lib/Meta/` modules define the compiler's internal data structures as First
types, enabling correctness of the compiler itself to be proved in First.

| Module | Contents | Formal guarantees |
|--------|----------|-------------------|
| `Meta/Name.first` | `Name`, `FVarId`, `MVarId` | `FVarId`/`MVarId` refined to non-empty strings; round-trip theorems |
| `Meta/Expr.first` | Kernel `Expr` ADT (BVar/FVar/MVar/Sort/Const/App/Lam/Pi/Lit/Let) | `EBVar`/`ESort` carry `Nat` — negative indices statically impossible; structural theorems |
| `Meta/Type.first` | `FirstType` ADT mirroring C++ `ast::Type` | `TyFun` params refined non-empty; reflexivity/symmetry/transitivity theorems |
| `Meta/ProofState.first` | `Hypothesis`, `Goal<n>`, `ProofState` | `Goal<n>` carries `Vec<Hypothesis, n>` — hypothesis count at the type level; `goalAddHyp : Goal<n> → Goal<n+1>` |
| `Meta/TacticM.first` | `TacticM<A>` state transformer monad | Monad laws (left/right identity) proved; `isClosingTactic` / `isSoundTactic` predicates |

**Self-hosting roadmap:**

| Step | Status | Description |
|------|--------|-------------|
| 1. C++ runtime (GC, IO, LLVM) | ✅ Done | The small kernel that cannot be replaced |
| 2. Expr/Type/ProofState as First types | ✅ `lib/Meta/` | Enables porting everything above the kernel |
| 3. Parser in First | 📋 Planned | Requires `Syntax`/token ADTs |
| 4. TacticM monad in First | ✅ `lib/Meta/TacticM.first` | Monad operations + correctness predicates |
| 5. Port tactics to First | 🔄 In progress | User-defined tactics work; built-ins still C++ |
| 6. Elaborator in First | 📋 Planned | Depends on steps 2–5 |
| 7. Module resolver in First | 📋 Planned | Depends on step 6 |
| 8. Bootstrap | 📋 Planned | Compile the compiler with itself |

---

## Formal Verification (`github.com/akkeshavan/first-self-verifier`)

Lean 4 mechanization of First's pure `function` fragment semantics.

| Component | Status | Notes |
|-----------|--------|-------|
| AST / Syntax (`Expr`, `Ty`, `BinOp`) | ✅ | Mirrors compiler's typed IR |
| Big-step evaluator (`evalFuel`) | ✅ | Fuel-indexed; total and kernel-reducible |
| Type system (`HasType`, `ValHasTy`) | ✅ | Includes `tVecLit`, `tVecIdx` rules |
| Environment compatibility (`EnvCompatible`) | ✅ | Ties `Ctx` to runtime `Env` |
| Preservation (`preservation_fuel`) | ✅ | Int, Bool, BinOp, Ite, LetIn, App, Vec<T,n> |
| Progress (`progress_fuel`) | ✅ | Int, Bool, BinOp, Ite, LetIn, App, Vec<T,n> |
| Refinement soundness | ✅ | `{x:Int\|P}` values satisfy `P` at every evaluation |
| Vec<T,n> preservation + progress | ✅ | `tVecLit` / `tVecIdx`; uses `forall₂_to_vecHasTy` |

---

## Community packages (akkeshavan/first-packages)

| Package | Version | Type | Status |
|---------|---------|------|--------|
| first-rand | 0.1.0 | Pure First | ✅ Released |
| first-base64 | 0.1.0 | Pure First | ✅ Released |
| first-hash | 0.1.0 | Pure First | ✅ Released |
| first-log | 0.1.0 | Pure First | ✅ Released |
| first-cli | 0.1.0 | Pure First | ✅ Released |
| first-collections | 0.1.0 | Pure First | ✅ Released |
| first-parsec | 0.1.0 | Pure First | ✅ Released |
| first-regex | 0.1.0 | Pure First | ✅ Released |
| first-process | 0.1.0 | Pure First | ✅ Released |
| first-uuid | 0.1.0 | Pure First (deps: first-rand) | ✅ Released |
| first-check | 0.1.0 | Pure First (deps: first-rand) | ✅ Released |
| first-sqlite | 0.1.0 | C FFI (libsqlite3) | ✅ Released |

All 12 packages ship darwin-arm64 and linux-x86_64 `.fpkg` artifacts.  
Install any by name: `fir install first-rand`  
Tested end-to-end in `github.com/akkeshavan/packages-tests` (macOS + Docker Linux).

---

## Known gaps / sync issues (as of 2026-12-03)

| Issue | Severity | Location | Status |
|-------|----------|----------|--------|
| Ch 7 user-defined List uses `null` sentinel; stdlib List uses `Nil` | Low | chapter-07 | Noted (intentional for educational chapter) |
| `--eval` and `--check` flags not documented in book | Low | main.cpp | Undocumented; not critical |
| `loop { break; }` not in Ch 5 (book has `for-in` only); **`while` is NOT a loop — parses as a fn call, runs once** | Medium | Ch 5 | Needs a dedicated section in Ch 5 |
| `let mut` syntax not documented (book uses `var`) | Low | — | Both work; book uses `var` |
| Generic type class auto-resolution inside `by { }` tactic blocks | Medium | ch 22 | Compiler in progress |
| Cross-module macros (imported macros from other modules) | Medium | macro_expander | Planned |
| `export interaction` + loop + multiple vars edge case | Low | parser | Known parser edge case |
| Generic record field access on parameterized types in IR | Low | ir_generator | Known IR gap |
| first-mathlib sibling repo not yet created | Medium | ch 23 | Planned work |
| `.firlib` compiled library format designed but not built | Medium | — | Planned work |

---

## How to update this file

When a new feature lands:
1. Add a row to the relevant section above.
2. Set status to ✅ Implemented.
3. Add the book chapter number if documented, or `—` if not.
4. Add representative test names if they exist.
5. Remove or move any matching 📋 Planned row.
6. Update the "Last updated" date and test suite count at the top.
