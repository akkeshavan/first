# The First Programming Language Book

First is a **functional-first** language that compiles to native code via LLVM. It combines the expressiveness of a modern functional language (like Haskell or ML) with a built-in theorem prover (like Lean 4). You can use First purely as a systems/application language, as a proof assistant, or as both at once.

### A word on type errors

Functional programming and dependent types give you enormous safety guarantees — but their error messages can be hard to decode, especially when you are learning. First ships a unique feature no other compiled language offers natively:

```bash
firstc --ai-errors -o out myfile.first
```

The compiler calls an LLM (Claude, GPT-4o, DeepSeek, or Kimi — whichever API key you have set) and appends a plain-English explanation under each type error. It is opt-in, falls back silently if no key is present, and is documented fully in [Chapter 1](chapter-01-getting-started.md#ai-powered-error-explanations).

All example code lives in the repository's **examples** directory. Run any example with `fir run` from its directory (see Chapter 1).

---

## Part I — First as a Programming Language

Learn First as a typed functional language: pure functions, algebraic data types, generics, type classes, dependent types, and the package ecosystem.

| Chapter | Title | Description |
|---------|-------|-------------|
| [1](chapter-01-getting-started.md) | **Getting Started** | Install First, create a project with `fir`, write Hello World; `--ai-errors` |
| [2](chapter-02-functions-and-interactions.md) | **Functions and Interactions** | Pure `function` vs side-effecting `interaction`; when to use which |
| [3](chapter-03-modules-import-export.md) | **Modules, Import, Export** | Split code into modules; `export` and `import` |
| [4](chapter-04-basic-types-expressions-type-inference.md) | **Basic Types and Expressions** | `Int`, `Float`, `Bool`, `String`; literals; type inference |
| [5](chapter-05-control-flow.md) | **Control Flow** | `if`, `for-in`, `range`, FizzBuzz |
| [6](chapter-06-records-and-pattern-matching.md) | **Records and Pattern Matching** | Record types, ADTs, `match`, destructuring |
| [7](chapter-07-Intro-to-generic-types.md) | **Generic Types** | Parametric polymorphism, generic functions and types |
| [8](chapter-08-recursion.md) | **Recursion** | Structural recursion, tail-call optimisation |
| [9](chapter-09-interfaces.md) | **Interfaces** | `interface` declarations, `implementation`, `ToString`/`Eq`/`Ord` |
| [10](chapter-10-array-functions.md) | **Arrays** | `Array<T>`, `arrayLength`, `insertAt`, `filter`, `reduce` |
| [11](chapter-11-date-functions.md) | **Date and Math** | `Date` and `Math` standard libraries |
| [12](chapter-12-dependent-types.md) | **Dependent Types** | `Vec<T,n>`, `Fin<n>`, Pi/Sigma types, dependent pattern matching |
| [13](chapter-13-refinement-types.md) | **Refinement Types** | `{x: T \| predicate}`, call-site checking, safe division |
| [14](chapter-14-higher-kinded-types.md) | **Higher-Kinded Types** | `Functor<F<_>>`, implementing HKTs for `Option` |
| [15](chapter-15-building-libraries.md) | **Building Libraries and Packages** | `fir.json`, `fir install`, publishing, the First ecosystem |

---

## Part II — First as a Theorem Prover

Use First's built-in proof system to state and verify mathematical theorems, prove properties of your programs, and contribute to the growing **first-mathlib** library.

| Chapter | Title | Description |
|---------|-------|-------------|
| [16](chapter-16-intro-theorem-proving.md) | **Introduction to Theorem Proving** | Why proofs? `theorem`, `Eq`, proof irrelevance |
| [17](chapter-17-basic-tactics.md) | **Basic Tactics** | `refl`, `ring`, `omega`, `linarith`, `decide`, `simp`, `have`, `exact` |
| [18](chapter-18-advanced-tactics.md) | **Advanced Tactics** | `induction`, `cases`, `calc`, `use`, `obtain`, `by_contra`, `push_neg` |
| [19](chapter-19-proving-programs.md) | **Proving Your Programs** | Theorems about functions you write; correctness proofs |
| [20](chapter-20-axioms-and-sorry.md) | **Axioms and @[simp]** | `axiom` declarations, `@[simp]` attributes, trusted foundations |
| [21](chapter-21-math-stdlib.md) | **The Math Standard Library** | `Nat`, `Int`, `Real`, `Rat`, `Complex`, `Bool`, `Set`, `List` |
| [22](chapter-22-type-classes-proofs.md) | **Type Classes in Proofs** | Generic theorems with `class`/`instance`/`[Constraint]` |
| [23](chapter-23-contributing-to-mathlib.md) | **Contributing to first-mathlib** | Write lemmas, use `axiom` stubs, submit PRs |

---

## Appendices

| Appendix | Title | Description |
|----------|-------|-------------|
| [A](appendix-A-math-functions.md) | **Math Functions** | Built-in `Math` library reference |
| [B](appendix-B-arraybuf.md) | **ArrayBuf** | Mutable array buffers and low-level memory |
| [C](appendix-C-monadic-operators.md) | **Monadic Operators in Interactions** | `>>=`, `>>`, `return` in interaction context |
| [D](appendix-D-type-reference.md) | **Type Reference** | Complete built-in type quick-reference |
| [E](appendix-E-concurrency-and-async.md) | **Concurrency and Async** | Channels, goroutine-style concurrency |
| [F](appendix-F-json-parser.md) | **Case Study: JSON Parser** | Building a real parser end-to-end |

---

## Examples

Each chapter has a matching project in the **examples** directory:

| Chapter | Example project |
|---------|----------------|
| 1 | `examples/chapter-01-hello`, `examples/chapter-01-print-and-println` |
| 2 | `examples/chapter-02-functions-and-interactions` |
| 3 | `examples/chapter-03-modules` |
| 4 | `examples/chapter-04-basic-expressions-types` |
| 5 | `examples/chapter-05-control-flow` |
| 6 | `examples/chapter-06-records-pattern-matching` |
| 7 | `examples/chapter-07-Intro-to-generic-types` |
| 8 | `examples/chapter-08-recursion` |
| 9 | `examples/chapter-09-interfaces` |
| 10 | `examples/chapter-10-Array-functions` |
| 11 | `examples/chapter-11-Date-functions` |
| 14 | `examples/chapter-14-HKT` |
| Appendix C | `examples/chapter-15-monadic-operators` |
| Appendix E | `examples/chapter-17-concurrency-async` |
| Appendix F | `examples/chapter-18-A-JSON-parser` |

From the repo root: `cd examples/chapter-N-... && fir run`

---

## Repo layout

- **first-book/** — this book (Markdown chapters)
- **examples/** — runnable `fir` projects for each chapter
- **lib/** — the First standard library (`.first` source)
- **docs/** — the language specification and grammar
- **test-suite/** — compiler test suite
