#pragma once

#include "first/ast/program.h"
#include "first/ast/declarations.h"
#include "first/ast/expressions.h"
#include "first/ast/types.h"
#include "first/error_reporter.h"
#include <memory>

namespace first {
namespace semantic {

// Generates proof-obligation theorems for functions annotated with
// @[requires(P)] / @[ensures(Q)].
//
// For each function with ensures, generates:
//   theorem funcName__spec(params...)(h_req_i: Eq(req_i, true)) -> Eq(ens_j, true) by { sorry; }
//
// The sorry placeholder is always a warning; override by providing the real proof.
class VCGenerator {
public:
    explicit VCGenerator(ErrorReporter& reporter);

    // Run on a fully parsed (but not yet type-checked) program.
    // Appends generated sorry-bodied theorems to program.functions.
    void run(ast::Program& program);

private:
    ErrorReporter& reporter_;

    void generateVC(ast::Program& program, ast::FunctionDecl* func);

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
