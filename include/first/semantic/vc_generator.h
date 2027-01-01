#pragma once

#include "first/ast/program.h"
#include "first/ast/declarations.h"
#include "first/ast/expressions.h"
#include "first/ast/types.h"
#include "first/error_reporter.h"
#include <memory>

namespace first {
namespace semantic {

// Generates proof-obligation theorems for functions and interactions annotated
// with @[requires(P)] / @[ensures(Q)].
//
// Phase 1 (functions):
//   theorem funcName__spec(params...)(h_req_i: Eq(req_i, true)) -> Eq(ens_j, true) by { sorry; }
//
// Phase 2 (State<S> interactions):
//   theorem intName__spec(params..., old_state: S, state: S)
//       (h_req_i: Eq(req_i, true)) -> Eq(ens_j, true) by { sorry; }
//   `old_state` = pre-state, `state` = post-state in both requires and ensures.
//   `result` in ensures is replaced by intName(params...).
//
// The sorry placeholder is a warning by default. With strictSpecs=true it becomes
// an error, making unverified obligations block compilation (--strict-specs flag).
class VCGenerator {
public:
    explicit VCGenerator(ErrorReporter& reporter, bool strictSpecs = false);

    // Run on a fully parsed (but not yet type-checked) program.
    // Appends generated sorry-bodied theorems to program.functions.
    void run(ast::Program& program);

private:
    ErrorReporter& reporter_;
    bool strictSpecs_;

    void generateVC(ast::Program& program, ast::FunctionDecl* func);
    void generateInteractionVC(ast::Program& program, ast::InteractionDecl* decl);

    // Deep-clone a type (for copying parameter types into spec theorem).
    std::unique_ptr<ast::Type> cloneType(const ast::Type* t);

    // Deep-clone an expression, optionally substituting 'result' with funcName(params).
    std::unique_ptr<ast::Expr> cloneExpr(const ast::Expr* e,
                                          const std::string& funcName,
                                          const std::vector<std::unique_ptr<ast::Parameter>>* params,
                                          const SourceLocation& loc,
                                          bool substituteResult);
};

} // namespace semantic
} // namespace first
