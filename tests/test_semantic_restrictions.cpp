#include "first/semantic/semantic_checker.h"
#include "first/compiler.h"
#include "first/ast/declarations.h"
#include "first/ast/statements.h"
#include "first/ast/expressions.h"
#include "first/ast/types.h"
#include "first/error_reporter.h"
#include "first/source_location.h"
#include "test_framework.h"

using namespace first;

// Helper: build a FunctionDecl with one `var x: Int = 10` in its body
static std::unique_ptr<ast::FunctionDecl> makeFuncWithVar(const SourceLocation& loc) {
    std::vector<std::unique_ptr<ast::Parameter>> params;
    auto returnType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int);
    std::vector<std::unique_ptr<ast::Stmt>> body;
    body.push_back(std::make_unique<ast::VariableDecl>(
        loc, "x", ast::VariableDecl::Mutability::Mutable,
        std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int),
        std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Int, "10")
    ));
    return std::make_unique<ast::FunctionDecl>(
        loc, "test", std::vector<ast::GenericParam>(),
        std::move(params), std::move(returnType), std::move(body)
    );
}

TEST(semantic_checker_mutable_var_in_pure_function_default_mode) {
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    SourceLocation loc(1, 1);
    // Default mode: `var` in a pure function is allowed (local mutation is
    // referentially transparent — same as let mut in Rust).
    auto func = makeFuncWithVar(loc);
    checker.checkFunction(func.get());
    ASSERT(!reporter.hasErrors(), "Default mode: var allowed in pure function");
}

TEST(semantic_checker_mutable_var_in_pure_function_strict_mode) {
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    checker.setStrictMode(true);
    SourceLocation loc(1, 1);
    // Strict mode: `var` in a pure function is an error — enforces FP style.
    auto func = makeFuncWithVar(loc);
    checker.checkFunction(func.get());
    ASSERT(reporter.hasErrors(), "Strict mode: var in pure function should be an error");
}

TEST(semantic_checker_mutable_var_in_interaction) {
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    
    SourceLocation loc(1, 1);
    
    // Create an interaction with mutable variable (should be OK)
    std::vector<std::unique_ptr<ast::Parameter>> params;
    auto returnType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int);
    std::vector<std::unique_ptr<ast::Stmt>> body;
    
    auto interaction = std::make_unique<ast::InteractionDecl>(
        loc, "test", std::vector<ast::GenericParam>(), std::move(params),
        std::move(returnType), std::move(body)
    );
    
    checker.checkInteraction(interaction.get());
    
    // Should NOT have reported an error (interactions allow mutable variables)
    ASSERT(!reporter.hasErrors(), "Should not report error for mutable variable in interaction");
}

TEST(semantic_checker_io_in_pure_function) {
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    
    SourceLocation loc(1, 1);
    
    // Create a pure function with I/O operation (should fail)
    std::vector<std::unique_ptr<ast::Parameter>> params;
    auto returnType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);
    
    std::vector<std::unique_ptr<ast::Stmt>> body;
    std::vector<std::unique_ptr<ast::Expr>> args;
    args.push_back(std::make_unique<ast::LiteralExpr>(
        loc, ast::LiteralExpr::LiteralType::String, "Hello"
    ));
    auto printCall = std::make_unique<ast::FunctionCallExpr>(loc, "print", std::move(args));
    body.push_back(std::make_unique<ast::ExprStmt>(loc, std::move(printCall)));
    
    auto func = std::make_unique<ast::FunctionDecl>(
        loc, "test", std::vector<ast::GenericParam>(), std::move(params),
        std::move(returnType), std::move(body)
    );
    
    checker.checkFunction(func.get());
    
    // Should have reported an error
    ASSERT(reporter.hasErrors(), "Should report error for I/O operation in pure function");
}

TEST(semantic_checker_io_in_interaction) {
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    
    SourceLocation loc(1, 1);
    
    // Create an interaction with I/O operation (should be OK)
    std::vector<std::unique_ptr<ast::Parameter>> params;
    auto returnType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Unit);
    
    std::vector<std::unique_ptr<ast::Stmt>> body;
    std::vector<std::unique_ptr<ast::Expr>> args;
    args.push_back(std::make_unique<ast::LiteralExpr>(
        loc, ast::LiteralExpr::LiteralType::String, "Hello"
    ));
    auto printCall = std::make_unique<ast::FunctionCallExpr>(loc, "print", std::move(args));
    body.push_back(std::make_unique<ast::ExprStmt>(loc, std::move(printCall)));
    
    auto interaction = std::make_unique<ast::InteractionDecl>(
        loc, "test", std::vector<ast::GenericParam>(), std::move(params),
        std::move(returnType), std::move(body)
    );
    
    checker.checkInteraction(interaction.get());
    
    // Should NOT have reported an error
    ASSERT(!reporter.hasErrors(), "Should not report error for I/O operation in interaction");
}

TEST(semantic_checker_immutable_var_in_pure_function) {
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    
    SourceLocation loc(1, 1);
    
    // Create a pure function with immutable variable (should be OK)
    std::vector<std::unique_ptr<ast::Parameter>> params;
    auto returnType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int);
    std::vector<std::unique_ptr<ast::Stmt>> body;
    
    auto func = std::make_unique<ast::FunctionDecl>(
        loc, "test", std::vector<ast::GenericParam>(), std::move(params),
        std::move(returnType), std::move(body)
    );
    
    checker.checkFunction(func.get());
    
    // Should NOT have reported an error
    ASSERT(!reporter.hasErrors(), "Should not report error for immutable variable in pure function");
}

// --- End-to-end strict mode tests (use the full Compiler API) ---

TEST(strict_mode_var_in_pure_function_is_error) {
    first::Compiler compiler;
    compiler.setStrictEffects(true);
    // var in a pure function must fail in strict mode
    const char* src =
        "function f() -> Int {\n"
        "  var x: Int = 10;\n"
        "  return x;\n"
        "}\n";
    compiler.compileFromString(src, "test_strict_var.first");
    ASSERT(compiler.getErrorReporter().hasErrors(),
           "Strict mode: var in pure function must be an error");
}

TEST(strict_mode_var_in_pure_function_allowed_by_default) {
    first::Compiler compiler;
    // Default (no --strict): var in a pure function is fine
    const char* src =
        "function f() -> Int {\n"
        "  var x: Int = 10;\n"
        "  return x;\n"
        "}\n";
    compiler.compileFromString(src, "test_default_var.first");
    ASSERT(!compiler.getErrorReporter().hasErrors(),
           "Default mode: var in pure function should compile cleanly");
}

TEST(strict_mode_for_in_allowed_in_pure_function) {
    first::Compiler compiler;
    compiler.setStrictEffects(true);
    // for-in in a pure function is allowed even in strict mode
    const char* src =
        "function f() -> Unit {\n"
        "  for i in 1..5 { let _ = i; };\n"
        "  return;\n"
        "}\n";
    compiler.compileFromString(src, "test_strict_forin.first");
    ASSERT(!compiler.getErrorReporter().hasErrors(),
           "Strict mode: for-in in pure function is still allowed");
}

TEST(strict_mode_var_in_interaction_always_allowed) {
    // Test at SemanticChecker level: var in an interaction is never restricted,
    // regardless of strict mode.
    ErrorReporter reporter;
    semantic::SemanticChecker checker(reporter);
    checker.setStrictMode(true);
    SourceLocation loc(1, 1);
    std::vector<std::unique_ptr<ast::Parameter>> params;
    auto returnType = std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int);
    std::vector<std::unique_ptr<ast::Stmt>> body;
    body.push_back(std::make_unique<ast::VariableDecl>(
        loc, "x", ast::VariableDecl::Mutability::Mutable,
        std::make_unique<ast::PrimitiveType>(loc, ast::PrimitiveType::Kind::Int),
        std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Int, "10")
    ));
    auto interaction = std::make_unique<ast::InteractionDecl>(
        loc, "f", std::vector<ast::GenericParam>(),
        std::move(params), std::move(returnType), std::move(body)
    );
    checker.checkInteraction(interaction.get());
    ASSERT(!reporter.hasErrors(),
           "Strict mode: var in interaction is always allowed");
}
