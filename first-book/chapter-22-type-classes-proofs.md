# Chapter 22: Type Classes in Proofs

Type classes in First let you write **generic theorems** that hold for any type satisfying a given algebraic contract. This chapter covers how the `class`/`instance`/`[Constraint]` system works, how to use it in proofs, and the planned algebraic hierarchy for first-mathlib.

---

## Syntax recap

You declare a type class with method signatures, provide instances for concrete types, and constrain generic functions with `[ClassName<T>]`:

```first
class Show<A> {
    function show(A) -> String;
}

instance Show<Int> {
    function show(x: Int) -> String {
        return intToString(x);
    }
}

instance Show<Bool> {
    function show(x: Bool) -> String {
        return if (x) { "true" } else { "false" };
    }
}

// Constrained generic function
function display<A>[Show<A>](x: A) -> String {
    return show(x);
}
```

Dispatch is resolved at compile time. The instance method `show` for `Show<Int>` compiles to IR name `__inst_Show_Int_show`; the call in `display` is monomorphised to the right mangled name.

---

## Multiple methods and multiple instances

A class can declare several methods; each instance must implement all of them:

```first
class Addable<A> {
    function zero() -> A;
    function add(A, A) -> A;
}

instance Addable<Int> {
    function zero() -> Int { return 0; }
    function add(x: Int, y: Int) -> Int { return x + y; }
}

instance Addable<Float> {
    function zero() -> Float { return 0.0; }
    function add(x: Float, y: Float) -> Float { return x + y; }
}

function sum<A>[Addable<A>](a: A, b: A) -> A {
    return add(a, b);
}
```

---

## Classes with theorem-shaped methods

A class method can be **theorem-typed** — its signature returns a proposition (`Eq(...)` or similar). This is how the first-mathlib algebraic hierarchy works:

```first
class AddCommMonoid<T> {
    function zero() -> T;
    function add(T, T) -> T;
    function add_comm(T, T) -> Eq(add(zero(), zero()), zero());
    function add_assoc(T, T, T) -> Eq(add(zero(), zero()), zero());
}
```

An instance provides concrete proofs for those methods:

```first
instance AddCommMonoid<Int> {
    function zero() -> Int { return 0; }
    function add(a: Int, b: Int) -> Int { return a + b; }
    function add_comm(a: Int, b: Int) -> Eq(a + b, b + a) by { ring; }
    function add_assoc(a: Int, b: Int, c: Int) -> Eq((a+b)+c, a+(b+c)) by { ring; }
}
```

---

## Writing generic theorems with constraints

Once instances are registered, write theorems that abstract over any type satisfying the constraint:

```first
// Works for Int, Real, Rat — any type with an Addable instance
theorem sum_zero<T>[Addable<T>](a: T) -> Eq(add(a, zero()), a) by {
    sorry;  // placeholder until full constraint resolution lands
}
```

The constraint syntax `<T>[ClassName<T>]` is parsed and type-checked. Full automatic instance resolution inside `by { ... }` tactic blocks is the remaining piece being completed in the compiler.

---

## The planned algebraic hierarchy

first-mathlib will define a layered hierarchy in `lib/Algebra.first`:

```first
class Semigroup<T> {
    function op(T, T) -> T;
    function assoc(T, T, T) -> Eq(op(op(zero(), zero()), zero()), op(zero(), op(zero(), zero())));
}

class Monoid<T> extends Semigroup<T> {
    function identity() -> T;
    function left_id(T) -> Eq(op(identity(), identity()), identity());
}

class Group<T> extends Monoid<T> {
    function inv(T) -> T;
    function inv_left(T) -> Eq(op(inv(identity()), identity()), identity());
}

class Ring<T> extends Group<T> {
    function mul(T, T) -> T;
    function distrib(T, T, T) -> Eq(mul(identity(), op(identity(), identity())), op(mul(identity(), identity()), mul(identity(), identity())));
}

class Field<T> extends Ring<T> {
    function div(T, T) -> T;
    function mul_inv(T) -> Eq(mul(identity(), div(identity(), identity())), identity());
}
```

Instances for `Int`, `Real`, `Rat`, and `Complex` will be added as the hierarchy solidifies.

---

## What works now (220/220 tests)

| Feature | Status |
|---------|--------|
| `class Name<T> { function sig; }` | Working |
| `instance Name<ConcreteType> { function impl; }` | Working |
| `[Constraint<T>]` on generic functions | Working |
| Theorem-typed class methods with `by { ... }` bodies | Working |
| Generic theorems with `<T>[Constraint<T>]` syntax | Parsed and type-checked |
| Auto instance resolution inside tactic blocks | In progress |

---

## Contributing the algebraic hierarchy

If you want to contribute class definitions or instances, see Chapter 23. The planned home is `lib/Algebra.first` in the first-mathlib repository. Good first contributions:

- `instance AddCommMonoid<Nat>` wired to existing `lib/Nat.first` lemmas
- `instance Ring<Int>` wired to `lib/Int.first`
- `instance Field<Real>` wired to `lib/Real.first` axioms

---

## Summary

- `class`/`instance`/`[Constraint<T>]` syntax is fully implemented and tested
- Class methods can be theorem-typed; instances provide `by { ... }` proofs
- Generic theorems abstract over any type satisfying a constraint
- Full auto-resolution in tactic blocks is the final piece; use `sorry` as a placeholder
- The algebraic hierarchy (`Monoid → Group → Ring → Field`) is designed and coming to first-mathlib

Chapter 23 covers contributing lemmas and class instances to **first-mathlib**.
