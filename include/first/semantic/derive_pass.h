#pragma once

namespace first {
namespace ast {
    class Program;
}
class ErrorReporter;
namespace semantic {

// Generates implementations for types with #derive(ToString, Eq, Ord).
// For ToString on record types: emits a helper function and ImplementationDecl.
// Modifies the program in place (adds functions and implementations).
// Reports diagnostics via errorReporter (may be nullptr for callers that don't have one).
void runDerivePass(ast::Program* program, ErrorReporter* errorReporter = nullptr);

} // namespace semantic
} // namespace first
