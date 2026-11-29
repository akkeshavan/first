# Chapter 22: Type Classes in Proofs

> **Note:** The type class proof system is under active development. This chapter documents the design and planned interface. The basic `class`/`instance` syntax is available now (see Part I, Chapter 9); the ability to write **generic theorems with class constraints** (`[Ring<T>] ⊢ theorem ...`) is coming in a future release.

---

## The goal: generic mathematical theorems

Right now, you can prove `add_comm` for `Int`, `Real`, and `Rat` separately:

```first
// Int version
theorem add_comm_int(a: Int, b: Int) -> Eq(a + b, b + a) by { ring; }

// Real version
theorem add_comm_real(a: Real, b: Real) -> Eq(add(a, b), add(b, a)) by {
    exact Real.add_comm(a, b);
}
```

With type class proofs, you will state it once:

```first
// Generic version — works for any type with a Ring instance
theorem add_comm<T>[Ring<T>](a: T, b: T) -> Eq(a + b, b + a) by {
    exact Ring.add_comm[T](a, b);
}
```

---

## Planned class hierarchy

The first-mathlib library plans to define the following algebraic hierarchy:

```first
// A type with an addition operation satisfying commutativity and associativity
class AddCommMonoid<T> {
    add_comm:  (a: T, b: T) -> Eq(a + b, b + a);
    add_assoc: (a: T, b: T, c: T) -> Eq((a + b) + c, a + (b + c));
    add_zero:  (a: T) -> Eq(a + 0, a);
}

// A type with + and * satisfying ring laws
class Ring<T> extends AddCommMonoid<T> {
    mul_comm:   (a: T, b: T) -> Eq(a * b, b * a);
    left_distrib: (a: T, b: T, c: T) -> Eq(a * (b + c), a*b + a*c);
    mul_one:    (a: T) -> Eq(a * 1, a);
    mul_zero:   (a: T) -> Eq(a * 0, 0);
}

// A ring with multiplicative inverses
class Field<T> extends Ring<T> {
    mul_inv: (a: T, h: Eq(a != 0, true)) -> Eq(a * (1/a), 1);
}

// An ordered type
class Ord<T> {
    le_refl:    (a: T) -> Eq(a <= a, true);
    le_antisymm: (a: T, b: T, ...) -> Eq(a, b);
    le_trans:   (a: T, b: T, c: T, ...) -> Eq(a <= c, true);
}
```

Instances would be:

```first
instance Ring<Int> {
    add_comm   = Int.add_comm;
    mul_comm   = Int.mul_comm;
    // ...
}

instance Field<Real> {
    add_comm   = Real.add_comm;
    mul_inv    = Real.mul_inv;
    // ...
}
```

---

## Generic theorems with class constraints

Once instances are registered, you can write theorems that work over any `Ring<T>`:

```first
// Works for Int, Real, Rat, Complex — anything with a Ring instance
theorem sq_nonneg<T>[OrderedRing<T>](a: T) -> Eq(a * a >= 0, true) by {
    // proof using Ring and Ord axioms
    sorry;
}

// Generic sum formula
theorem sum_zero<T>[AddCommMonoid<T>](a: T) -> Eq(a + 0, a) by {
    exact AddCommMonoid.add_zero[T](a);
}
```

---

## What works now

The `class` / `instance` syntax from Part I Chapter 9 works for **programming** (method dispatch, interface satisfaction). The proof-relevant form — where class methods include theorem types — is the upcoming feature.

You can already write:

```first
// A class with a method that happens to be a theorem-shaped function
class Eq<T> {
    eq_refl: (a: T) -> Eq(a == a, true);
}

instance Eq<Int> {
    eq_refl = function(a: Int) -> Eq(a == a, true) { return decide(); };
}
```

The constraint syntax in proof theorems (`theorem foo<T>[Ring<T>]`) and automatic instance resolution inside `by { ... }` blocks are the pieces still being implemented.

---

## Contributing

If you are interested in contributing the algebraic hierarchy, see Chapter 23 (Contributing to first-mathlib). The class definitions live in `lib/Algebra.first` (planned).

---

## Summary

- Generic theorems with class constraints reduce proof duplication across types
- Planned algebraic hierarchy: `AddCommMonoid → Ring → Field`, `Ord`, `OrderedRing`
- Class/instance syntax works now for programming; proof-generic form is coming
- The standard library modules (`Int`, `Real`, `Rat`) will become instances of these classes

Chapter 23 covers contributing lemmas to **first-mathlib** — the community mathematics library.
