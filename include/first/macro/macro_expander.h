#pragma once

#include "first/ast/program.h"
#include "first/ast/expressions.h"
#include "first/ast/statements.h"
#include "first/error_reporter.h"
#include "first/semantic/module_resolver.h"
#include <map>
#include <memory>
#include <string>
#include <vector>

namespace first {
namespace macro {

// A compile-time value produced by the macro interpreter.
struct InterpreterVal {
    enum class Tag { Unit, Int, Float, Bool, String, Array, Record, Syntax };
    Tag tag = Tag::Unit;

    int64_t intVal = 0;
    double  floatVal = 0.0;
    bool    boolVal = false;
    std::string strVal;
    std::vector<InterpreterVal> arrayVal;
    std::map<std::string, InterpreterVal> recordVal;

    // Syntax value — represents an AST fragment that can be spliced.
    struct SyntaxNode {
        // kind: "unit","atom","int","str","bool","list","node"
        std::string kind;
        std::string strVal;
        int64_t intVal = 0;
        bool boolVal = false;
        std::string nodeTag; // for kind=="node"
        std::vector<std::shared_ptr<SyntaxNode>> children;
    };
    std::shared_ptr<SyntaxNode> syntaxVal;

    static InterpreterVal makeUnit()   { InterpreterVal v; v.tag = Tag::Unit;   return v; }
    static InterpreterVal makeInt(int64_t i)  { InterpreterVal v; v.tag = Tag::Int;    v.intVal   = i; return v; }
    static InterpreterVal makeFloat(double d) { InterpreterVal v; v.tag = Tag::Float;  v.floatVal = d; return v; }
    static InterpreterVal makeBool(bool b)    { InterpreterVal v; v.tag = Tag::Bool;   v.boolVal  = b; return v; }
    static InterpreterVal makeStr(std::string s) { InterpreterVal v; v.tag = Tag::String; v.strVal = std::move(s); return v; }
    static InterpreterVal makeArray(std::vector<InterpreterVal> a) { InterpreterVal v; v.tag = Tag::Array; v.arrayVal = std::move(a); return v; }
    static InterpreterVal makeSyntax(std::shared_ptr<SyntaxNode> sn) { InterpreterVal v; v.tag = Tag::Syntax; v.syntaxVal = std::move(sn); return v; }

    bool isSyntax() const { return tag == Tag::Syntax && syntaxVal; }
};

// MacroExpander: collects macro declarations, then walks the program replacing
// macro call-sites with expanded AST nodes.
class MacroExpander {
public:
    MacroExpander(first::ErrorReporter& reporter);

    // Supply the module resolver so exported macros from imported modules are visible.
    void setModuleResolver(semantic::ModuleResolver* resolver) { moduleResolver_ = resolver; }

    // Run macro expansion on the entire program in-place (before type-checking).
    void expand(ast::Program* program);

private:
    first::ErrorReporter& reporter_;
    semantic::ModuleResolver* moduleResolver_ = nullptr;
    std::map<std::string, ast::MacroDecl*> macros_;
    int gensymCounter_ = 0;
    int evalDepth_ = 0;
    static constexpr int kMaxDepth = 100;

    // --- Interpreter ---
    using Env = std::map<std::string, InterpreterVal>;
    InterpreterVal eval(ast::Expr* expr, Env& env);
    InterpreterVal evalStmts(const std::vector<std::unique_ptr<ast::Stmt>>& stmts, Env& env);
    InterpreterVal evalBuiltin(const std::string& name,
                                const std::vector<InterpreterVal>& args,
                                const SourceLocation& loc);

    // --- Syntax <-> AST ---
    InterpreterVal exprToSyntax(ast::Expr* expr, Env& env);
    std::unique_ptr<ast::Expr> syntaxToExpr(const InterpreterVal& sv, const SourceLocation& loc);
    std::unique_ptr<ast::Stmt> syntaxToStmt(const InterpreterVal& sv, const SourceLocation& loc);

    std::shared_ptr<InterpreterVal::SyntaxNode> makeSNode(std::string kind) {
        auto sn = std::make_shared<InterpreterVal::SyntaxNode>();
        sn->kind = std::move(kind);
        return sn;
    }

    // --- AST rewriter ---
    std::unique_ptr<ast::Expr> expandExpr(ast::Expr* expr);
    std::unique_ptr<ast::Stmt> expandStmt(ast::Stmt* stmt);
    void expandFunction(ast::FunctionDecl* fn);
    void expandInteraction(ast::InteractionDecl* fn);

    // Expand a macro call: returns the expanded expression.
    std::unique_ptr<ast::Expr> expandMacroCall(const std::string& macroName,
                                                const std::vector<std::unique_ptr<ast::Expr>>& args,
                                                const SourceLocation& loc);

    std::string gensym(const std::string& base);
    void error(const SourceLocation& loc, const std::string& msg);
};

} // namespace macro
} // namespace first
