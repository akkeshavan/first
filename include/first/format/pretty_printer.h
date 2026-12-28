#pragma once

#include "first/ast/program.h"
#include <string>

namespace first {

class PrettyPrinter {
public:
    std::string format(const ast::Program& program);

    // Public single-expression formatter — useful for error messages.
    std::string formatExprPublic(const ast::Expr* expr) { return formatExpr(expr); }

private:
    int indent_ = 0;
    std::string out_;

    void emit(const std::string& s) { out_ += s; }
    void emitIndent() { out_ += std::string(indent_ * 4, ' '); }
    void newline() { out_ += '\n'; }
    void blankLine() { out_ += '\n'; }

    void formatProgram(const ast::Program& program);
    void formatFunctionDecl(const ast::FunctionDecl& decl);
    void formatTypeDecl(const ast::TypeDecl& decl);
    void formatClassDecl(const ast::ClassDecl& decl);
    void formatInstanceDecl(const ast::InstanceDecl& decl);
    void formatTacticDeclNode(const ast::TacticDecl& decl);

    std::string formatExpr(const ast::Expr* expr);
    std::string formatType(const ast::Type* type);
    std::string formatParam(const ast::Parameter& param);
    std::string formatGenericParams(const std::vector<ast::GenericParam>& gps,
                                    const std::vector<ast::FunctionDecl::ClassConstraint>& constraints = {});
    std::string formatTactic(const ast::TacticNode& tac);
    std::string formatTacticBlock(const std::vector<ast::TacticNode>& tactics);
    std::string formatPattern(const ast::Pattern* pat);
    std::string formatStmt(const ast::Stmt* stmt, int extraIndent = 0);
    std::string formatBody(const std::vector<std::unique_ptr<ast::Stmt>>& body);
};

} // namespace first
