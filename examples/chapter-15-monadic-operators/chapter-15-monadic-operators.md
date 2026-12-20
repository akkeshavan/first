# Chapter 15: Monadic operators

**Monadic operators** (`>>=`, `>>`, `<$>`, `<*>`) are composition tools. They are allowed inside both `function` and `interaction` declarations — purity is determined by the operand types, not by which keyword encloses the expression.

A chain of `>>=` over `Option<T>` values is entirely pure. A chain over I/O operations is effectful. The compiler enforces the purity boundary at the operand level, not at the operator level.

## The four operators

| Operator | Name  | Desugaring                            | Meaning |
|----------|-------|---------------------------------------|---------|
| `>>=`    | bind  | `bind(m, f)`                         | Run `m`; if it succeeds, pass the result to `f`. |
| `>>`     | then  | `then(m, n)`                          | Run `m`, then `n`; return the result of `n`. Both sides are evaluated; for pure `Option`/`Result` chains this is safe. See note below. |
| `<$>`    | fmap  | `fmap(f, m)`                         | Apply pure function `f` to the value inside `m`. |
| `<*>`    | apply | `apply(f, m)`                        | Apply a function inside a context to a value inside a context. |

The Prelude exports `bind`, `fmap`, and `apply` for `Option<T>`. For `Result<T,E>` use `andThen` and `mapResult` directly (2-parameter HKT dispatch is not yet supported).

## Pure Option chains inside a `function`

```first
function safeDivide(a: Int, b: Int) -> Option<Int> {
  return if (b == 0) { None() } else { Some(a / b) };
}

function parsePositive(n: Int) -> Option<Int> {
  return if (n > 0) { Some(n) } else { None() };
}

// Pure function — >>= is not restricted to interactions.
function calculateRatio(a: Int, b: Int) -> Option<Int> {
  return parsePositive(b)
      >>= function(divisor: Int) -> Option<Int> {
            return safeDivide(a, divisor);
          };
}
```

`calculateRatio(100, 4)` returns `Some(25)`. `calculateRatio(100, 0)` returns `None` — the division is never attempted when `parsePositive` fails.

## Lifting a pure function with `<$>`

```first
// Apply a pure transformation inside the Option context.
function doubleIfPresent(opt: Option<Int>) -> Option<Int> {
  return (function(x: Int) -> Int { return x * 2; }) <$> opt;
}
```

## Result error propagation

For `Result<T, E>` use `andThen` to chain computations that may fail:

```first
function parseInt(s: String) -> Result<Int, String> { ... }
function requirePositive(n: Int) -> Result<Int, String> { ... }

// Pure function: parse then validate.
function parseAndValidate(s: String) -> Result<Int, String> {
  return parseInt(s)
         |> function(r: Result<Int, String>) -> Result<Int, String> {
              return andThen(r, requirePositive);
            };
}
```

## Mixed pipeline: pure stages inside an interaction

The interaction owns the I/O boundary; the pure functions stay pure:

```first
function double(n: Int) -> Int  { return n * 2; }
function clamp(n: Int) -> Int   { return if (n > 100) { 100 } else { n }; }

interaction runPipeline() -> Unit {
  let raw = readLine();
  let r   = parseInt(raw);
  match r {
    Ok(n)    => println(intToString(double(clamp(n)))),
    Err(msg) => println("Error: " + msg)
  };
  return;
}
```

Each pure stage can be verified in isolation. The interaction composes them and handles effects at the boundary.

## Note on `>>` and sequencing

`a >> b` desugars to `then(a, b)`. Both sides are evaluated before `then` is called (eager evaluation). For pure `Option`/`Result` chains this is safe — there are no side effects to sequence.

For interactions, eager evaluation means the second computation runs unconditionally even if the first fails. For example:

```first
// Both authenticate and deleteAccount execute; then decides the result.
// This is the current behaviour — a correctness limitation for interaction chains.
authenticate(user) >> deleteAccount(user)
```

This will be fixed in a future phase when first-class `Interaction<T>` types land, enabling the compiler to generate deferred execution (the do-block already does this correctly via lambda-wrapped continuations).

## Effect propagation rules

| First computation | Second computation | Result      |
|-------------------|-------------------|-------------|
| Pure              | Pure              | Pure        |
| Pure              | Interaction       | Interaction |
| Interaction       | Pure              | Interaction |
| Interaction       | Interaction       | Interaction |

A composed expression is an interaction if and only if at least one of its stages is an interaction. The compiler infers this from the types — the programmer does not need to annotate it.
