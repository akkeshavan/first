#pragma once
#include <string>
#include <unordered_map>
#include <unordered_set>

namespace first {
namespace proof {

// Core axiom environment for First's CIC kernel.
// Tracks the globally-known logical constants (Eq, And, Or, True, False, Nat, …)
// and their universe levels so the checker can validate Const proof-term nodes.
//
// Design follows Lean 4 (de Moura 2013-2021): small auditable core, explicit axiom list.
// Universe polymorphism and inductive type recursors are Phase 2.
class Environment {
public:
    enum class ConstKind {
        Prop,          // a Prop-valued axiom (e.g. propext, funext)
        TypeIntro,     // a type constructor (e.g. And, Or, Eq)
        DataIntro,     // a constructor / intro rule (e.g. And.intro, Or.inl)
        Elim,          // an eliminator / recursor (e.g. Eq.subst, Or.elim)
        Def,           // a defined theorem (checked proof)
    };

    struct AxiomEntry {
        std::string name;
        ConstKind kind;
        // Informal type description — for diagnostics only.
        // Phase 2 will store a full ProofTerm type here.
        std::string typeDesc;
    };

    // Singleton populated with First's core logical axioms.
    static const Environment& core();

    bool hasConst(const std::string& name) const;
    const AxiomEntry* lookup(const std::string& name) const;

    // Add a theorem (from a checked `by { }` block) to the environment.
    void addDef(std::string name, std::string typeDesc);

private:
    Environment();  // core() uses this to build the singleton
    std::unordered_map<std::string, AxiomEntry> entries_;
    void add(AxiomEntry e) { entries_.emplace(e.name, std::move(e)); }
};

} // namespace proof
} // namespace first
