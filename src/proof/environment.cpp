#include "first/proof/environment.h"

namespace first {
namespace proof {

// ---------------------------------------------------------------------------
// Core axiom list — mirrors Lean 4's Init.Prelude logical constants.
// Keep this list under ~100 entries so the kernel remains auditable.
// ---------------------------------------------------------------------------

Environment::Environment() {
    // ---- Equality ----
    add({"Eq",        ConstKind::TypeIntro, "Eq  : {α : Sort u} → α → α → Prop"});
    add({"Eq.refl",   ConstKind::DataIntro, "Eq.refl  : ∀ {α} (a : α), Eq a a"});
    add({"Eq.symm",   ConstKind::Elim,      "Eq.symm  : Eq a b → Eq b a"});
    add({"Eq.trans",  ConstKind::Elim,      "Eq.trans : Eq a b → Eq b c → Eq a c"});
    add({"Eq.subst",  ConstKind::Elim,      "Eq.subst : {motive : α → Prop} → Eq a b → motive a → motive b"});
    add({"Eq.mpr",    ConstKind::Elim,      "Eq.mpr   : Eq α β → α → β"});
    add({"congrArg",  ConstKind::Elim,      "congrArg : Eq a b → Eq (f a) (f b)"});

    // ---- Conjunction ----
    add({"And",       ConstKind::TypeIntro, "And : Prop → Prop → Prop"});
    add({"And.intro", ConstKind::DataIntro, "And.intro : P → Q → And P Q"});
    add({"And.left",  ConstKind::Elim,      "And.left  : And P Q → P"});
    add({"And.right", ConstKind::Elim,      "And.right : And P Q → Q"});

    // ---- Disjunction ----
    add({"Or",        ConstKind::TypeIntro, "Or : Prop → Prop → Prop"});
    add({"Or.inl",    ConstKind::DataIntro, "Or.inl  : P → Or P Q"});
    add({"Or.inr",    ConstKind::DataIntro, "Or.inr  : Q → Or P Q"});
    add({"Or.elim",   ConstKind::Elim,      "Or.elim : Or P Q → (P → R) → (Q → R) → R"});

    // ---- True / False ----
    add({"True",       ConstKind::TypeIntro, "True : Prop"});
    add({"True.intro", ConstKind::DataIntro, "True.intro : True"});
    add({"False",      ConstKind::TypeIntro, "False : Prop"});
    add({"False.elim", ConstKind::Elim,      "False.elim : False → C"});
    add({"absurd",     ConstKind::Elim,      "absurd : P → ¬P → Q"});

    // ---- Negation ----
    add({"Not",        ConstKind::TypeIntro, "Not : Prop → Prop  (sugar: Not P ≡ P → False)"});
    add({"Not.intro",  ConstKind::DataIntro, "Not.intro : (P → False) → Not P"});

    // ---- Iff ----
    add({"Iff",        ConstKind::TypeIntro, "Iff : Prop → Prop → Prop"});
    add({"Iff.intro",  ConstKind::DataIntro, "Iff.intro  : (P → Q) → (Q → P) → Iff P Q"});
    add({"Iff.mp",     ConstKind::Elim,      "Iff.mp     : Iff P Q → P → Q"});
    add({"Iff.mpr",    ConstKind::Elim,      "Iff.mpr    : Iff P Q → Q → P"});

    // ---- Natural numbers (Peano) ----
    add({"Nat",         ConstKind::TypeIntro, "Nat : Type 0"});
    add({"Nat.zero",    ConstKind::DataIntro, "Nat.zero : Nat"});
    add({"Nat.succ",    ConstKind::DataIntro, "Nat.succ : Nat → Nat"});
    add({"Nat.rec",     ConstKind::Elim,      "Nat.rec : motive 0 → (∀ n, motive n → motive (n+1)) → ∀ n, motive n"});
    add({"Nat.add",     ConstKind::Def,       "Nat.add : Nat → Nat → Nat"});
    add({"Nat.mul",     ConstKind::Def,       "Nat.mul : Nat → Nat → Nat"});
    add({"Nat.le",      ConstKind::TypeIntro, "Nat.le  : Nat → Nat → Prop"});
    add({"Nat.lt",      ConstKind::TypeIntro, "Nat.lt  : Nat → Nat → Prop"});

    // ---- Bool ----
    add({"Bool",        ConstKind::TypeIntro, "Bool : Type 0"});
    add({"Bool.true",   ConstKind::DataIntro, "Bool.true  : Bool"});
    add({"Bool.false",  ConstKind::DataIntro, "Bool.false : Bool"});

    // ---- Existential ----
    add({"Exists",      ConstKind::TypeIntro, "Exists : (α → Prop) → Prop"});
    add({"Exists.intro",ConstKind::DataIntro, "Exists.intro : ∀ a, P a → Exists P"});
    add({"Exists.elim", ConstKind::Elim,      "Exists.elim  : Exists P → (∀ a, P a → Q) → Q"});

    // ---- Classical axioms (accepted as holes for now) ----
    add({"Classical.em",         ConstKind::Prop, "em        : ∀ P, Or P (Not P)"});
    add({"Classical.choice",     ConstKind::Prop, "choice    : Nonempty α → α"});
    add({"propext",              ConstKind::Prop, "propext   : Iff P Q → Eq P Q"});
    add({"funext",               ConstKind::Prop, "funext    : (∀ x, f x = g x) → f = g"});
    add({"Quot",                 ConstKind::Prop, "Quot      : (α → α → Prop) → Type"});
}

const Environment& Environment::core() {
    static Environment inst;
    return inst;
}

bool Environment::hasConst(const std::string& name) const {
    return entries_.count(name) > 0;
}

const Environment::AxiomEntry* Environment::lookup(const std::string& name) const {
    auto it = entries_.find(name);
    return it == entries_.end() ? nullptr : &it->second;
}

void Environment::addDef(std::string name, std::string typeDesc) {
    entries_.emplace(name, AxiomEntry{std::move(name), ConstKind::Def, std::move(typeDesc)});
}

} // namespace proof
} // namespace first
