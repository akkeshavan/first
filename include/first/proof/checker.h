#pragma once
#include "first/proof/proof_term.h"
#include "first/proof/environment.h"
#include "first/ast/types.h"
#include <string>
#include <unordered_map>
#include <vector>

namespace first {
namespace proof {

// First's minimal CIC proof kernel.
//
// Architecture follows the LCF / de Bruijn criterion:
//   - Kernel is small (< 400 LOC) and independently auditable.
//   - ProofTerm nodes are ONLY constructed by the tactic engine; the kernel
//     only *verifies* them — it never constructs new terms.
//   - Category-1 tactics (structural CIC rules) are fully checked here.
//   - Category-2/3 tactics leave Hole("oracle:...") nodes that are accepted
//     as already verified by Z3; the kernel records but does not re-check them.
//   - Universe polymorphism and iota-reduction are Phase 2.
//
// Design informed by Lean 4 src/kernel/type_checker.h (de Moura 2013-2021,
// Apache 2.0).  Key differences:
//   - No metavariables (elaboration is done before kernel runs).
//   - Goal types are First ast::Type* rather than a separate CIC Expr.
//   - No delta-reduction needed yet (no user opaque definitions in Prop layer).
class ProofChecker {
public:
    struct CheckResult {
        bool ok = true;
        std::string error;
        // Number of Hole nodes encountered (oracle-trusted sub-proofs)
        int holes = 0;

        static CheckResult success(int holes = 0) { return {true, "", holes}; }
        static CheckResult fail(std::string msg)  { return {false, std::move(msg), 0}; }

        CheckResult merge(const CheckResult& other) const {
            if (!ok) return *this;
            if (!other.ok) return other;
            return {true, "", holes + other.holes};
        }
    };

    // Local hypothesis context: name → proposition type.
    using Context = std::unordered_map<std::string, ast::Type*>;

    // Check that `term` is a valid proof of `goalType` in `ctx`.
    // `env` defaults to Environment::core(); pass a custom one for user theorems.
    CheckResult check(const ProofTerm& term,
                      ast::Type* goalType,
                      const Context& ctx,
                      const Environment& env = Environment::core()) const;

private:
    // Flatten App spine: `(((f a1) a2) a3)` → (f*, [a1*, a2*, a3*])
    static std::pair<const ProofTerm*, std::vector<const ProofTerm*>>
    collectApp(const ProofTerm& t);

    // Handle a Const or App-of-Const against a known goal type.
    CheckResult checkConstApp(const std::string& cname,
                              const std::vector<const ProofTerm*>& args,
                              ast::Type* goal,
                              const Context& ctx,
                              const Environment& env) const;

    // Check a Lam node against a function-type goal (intro rule).
    CheckResult checkLam(const ProofTerm& term,
                         ast::Type* goal,
                         const Context& ctx,
                         const Environment& env) const;

    // Check a Let node: infer value type, extend context, check body.
    CheckResult checkLet(const ProofTerm& term,
                         ast::Type* goal,
                         const Context& ctx,
                         const Environment& env) const;

    // Try to infer the type of `term` from the context (best-effort).
    // Returns nullptr if the type cannot be determined without a full CIC environment.
    ast::Type* tryInferType(const ProofTerm& term,
                            const Context& ctx,
                            const Environment& env) const;

    // Structural type equality for proposition types (no WHNF needed for props).
    static bool propsMatch(ast::Type* a, ast::Type* b);

    // Extract type args from a ParameterizedType, or empty if not one.
    static std::vector<ast::Type*> paramArgs(ast::Type* t);
    static std::string paramBase(ast::Type* t);  // "" if not ParameterizedType/GenericType

    // Arena for type objects constructed during inference (e.g. flipped EqTypes).
    // Raw pointers into this arena are safe for the checker's lifetime.
    mutable std::vector<std::unique_ptr<ast::Type>> typeArena_;
};

} // namespace proof
} // namespace first
