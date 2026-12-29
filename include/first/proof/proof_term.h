#pragma once
#include <functional>
#include <memory>
#include <string>
#include <vector>

namespace first {
namespace ast { class Type; }
namespace proof {

// CIC proof term — 8-constructor IR shared structurally with Lean 4's kernel.
// Built by Category-1 tactics (exact, intro, apply, have, constructor, rfl, symm, assumption).
// Category-2/3 tactics (ring, omega, aesop) leave a Hole that the kernel cannot check yet.
struct ProofTerm {
    enum class Kind {
        FVar,   // free variable (hypothesis reference): name
        BVar,   // de Bruijn bound variable: idx
        Const,  // global constant / axiom / theorem: name
        App,    // application: children[0]=fn, children[1]=arg
        Lam,    // lambda abstraction: binder_name, body=children[0]
        Pi,     // pi type: binder_name, domain=children[0], codomain=children[1]
        Let,    // let binding: binder_name, val=children[0], body=children[1]
        Hole,   // unfilled: holeDesc explains why (oracle tactic or complex eliminator)
    };

    Kind kind;
    std::string name;           // FVar: hyp name; Const: global name; Lam/Pi/Let: binder
    int idx = 0;                // BVar only
    std::string holeDesc;       // Hole only
    // Let only: declared type of bound value. Shared ownership so the type outlives lambdas.
    std::shared_ptr<ast::Type> typeAnnotation;

    std::vector<std::unique_ptr<ProofTerm>> children;

    // Factories
    static std::unique_ptr<ProofTerm> fvar(std::string name);
    static std::unique_ptr<ProofTerm> bvar(int idx);
    static std::unique_ptr<ProofTerm> constant(std::string name);
    static std::unique_ptr<ProofTerm> app(std::unique_ptr<ProofTerm> fn,
                                           std::unique_ptr<ProofTerm> arg);
    static std::unique_ptr<ProofTerm> lam(std::string binder,
                                           std::unique_ptr<ProofTerm> body);
    static std::unique_ptr<ProofTerm> let_(std::string binder,
                                            std::unique_ptr<ProofTerm> val,
                                            std::unique_ptr<ProofTerm> body,
                                            std::shared_ptr<ast::Type> typeAnnotation = nullptr);
    static std::unique_ptr<ProofTerm> hole(std::string desc);

    bool isComplete() const;        // true if no Hole anywhere in tree
    std::string display() const;    // human-readable (for diagnostics)
    std::unique_ptr<ProofTerm> clone() const;
};

// Continuation called when a proof goal is closed with its proof term.
// Copyable by design (captures only shared_ptr / string, never unique_ptr).
using ProofCont = std::function<void(std::unique_ptr<ProofTerm>)>;

} // namespace proof
} // namespace first
