# Chapter 12: Dependent Types

Dependent types let the **type** of a value depend on another **value**. First supports a practical subset: length-indexed vectors, bounded naturals, and dependent pairs. These let the compiler catch whole categories of bugs — wrong-length arguments, out-of-bounds access, mismatched zip — at compile time rather than at runtime.

---

## Vec\<T, n\> — length-indexed vectors

`Vec<T, n>` is an array of exactly `n` elements of type `T`. The length is part of the type.

```first
import "Vec";

// vzip requires both arguments to have the same length n — enforced by type checker
let xs: Vec<Int, 3> = [1, 2, 3];
let ys: Vec<Int, 3> = [4, 5, 6];
let pairs = vzip(xs, ys);   // OK: both have length 3
```

If you try to zip vectors of different lengths, the compiler rejects it:

```first
let as: Vec<Int, 2> = [1, 2];
let bs: Vec<Int, 3> = [3, 4, 5];
let bad = vzip(as, bs);   // ERROR: Vec length mismatch: 2 vs 3
```

### Vec operations

```first
import "Vec";

// head: safe — requires the Vec to be non-empty (length ≥ 1)
export function head<T>(v: Vec<T, n>) -> T

// replicate: fill a Vec of exactly n copies of x
export function replicate<T>(n: Int, x: T) -> Vec<T, n>

// vecConcat: concatenation, lengths add
export function vecConcat<T, m, n>(a: Vec<T, m>, b: Vec<T, n>) -> Vec<T, m+n>

// singleton: create a Vec of exactly one element
export function singleton<T>(x: T) -> Vec<T, 1>
```

`head` on a `Vec<T, 0>` is a type error — you get a compile-time guarantee, not a runtime crash.

### Creating Vecs

```first
import "Vec";

// Vec literals: same syntax as Array
let v3: Vec<String, 3> = ["alice", "bob", "carol"];

// replicate
let zeros: Vec<Int, 5> = replicate(5, 0);

// build from array — the Int n becomes the length index
let v: Vec<Float, 4> = [1.0, 2.0, 3.0, 4.0];
```

---

## Fin\<n\> — bounded naturals

`Fin<n>` is a natural number that is **strictly less than `n`**. It is the type-safe index for a `Vec<T, n>`.

```first
import "Fin";

// mkFin: creates a Fin<n> if 0 <= i < n, panics otherwise (checked at runtime)
let i: Fin<5> = mkFin(3);   // OK: 3 < 5
let j: Fin<5> = mkFin(5);   // runtime error: 5 is not < 5

// safeIndex: index a Vec with a Fin — always in bounds
let v: Vec<String, 3> = ["x", "y", "z"];
let elem: String = safeIndex(v, mkFin(1));   // "y"
```

The key benefit: if you have a `Fin<n>`, using it to index a `Vec<T, n>` can **never** be out of bounds — the type checker guarantees it.

---

## Dependent pairs (Sigma types)

`DPair<A, B>` is a pair `(x: A, y: B(x))` where the type of the second component depends on the value of the first.

```first
import "DPair";

// MkDPair(first, second)
let p: DPair<Int, ...> = MkDPair(3, "three");

// extract components
let n: Int = p.first;
let s = p.second;   // type depends on p.first
```

Dependent pairs are useful when you need to return a value together with a proof about it, or when different branches produce values of different (but related) types.

---

## Pi types (dependent functions)

A Pi type is a function whose **return type depends on the argument value**. In First, `replicate` is an example:

```first
// Return type Vec<T, n> depends on the value of the Int argument n
export function replicate<T>(n: Int, x: T) -> Vec<T, n>
```

The compiler tracks the relationship between the value `n` passed at the call site and the length index on the returned `Vec`. This is what allows:

```first
let a = replicate(3, 0);   // type: Vec<Int, 3>
let b = replicate(5, "");  // type: Vec<String, 5>
let c = vecConcat(a, ...); // type: Vec<Int, 3+...>
```

---

## Dependent pattern matching

You can match on a value and have different branches produce types that reflect the matched value:

```first
import "Vec";

function sumVec(v: Vec<Int, n>) -> Int {
  match v {
    []     => 0,
    [h, ...t] => h + sumVec(t)
  }
}
```

The match knows that in the `[h, ...t]` branch, `t` has type `Vec<Int, n-1>`. The length decreases by 1 at each recursive call, giving the compiler a proof of termination.

---

## When to use dependent types

| Use case | Type to reach for |
|----------|------------------|
| Fixed-size buffer | `Vec<T, n>` |
| Safe array index | `Fin<n>` with `safeIndex` |
| Return value with size proof | `DPair` or return `Vec<T, n>` |
| Matrix operations (m×n) | `Vec<Vec<T, n>, m>` |
| Existential size | `DPair<Int, Vec<T, _>>` |

---

## Common pitfalls

**Don't mix `Array<T>` and `Vec<T, n>` carelessly.** An `Array<T>` has no compile-time length. Converting to `Vec<T, n>` requires you to supply or check the length, which may involve `safeGet` / `Option<T>`.

**Length expressions must be linear.** The type checker handles `m+n`, `n-1`, `2*n` but not arbitrary functions over lengths.

---

## Summary

- `Vec<T, n>` — Array with compile-time length guarantee
- `Fin<n>` — Bounded index for safe array access
- `DPair<A, B>` — Dependent pair (Sigma type)
- Dependent functions — return type depends on argument value
- Dependent pattern matching — branches narrow the type index

Chapter 13 covers **refinement types**, which let you constrain values with arbitrary boolean predicates rather than just length invariants.
