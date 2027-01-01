 #pragma once

 #include "first/ast/program.h"
 #include "first/ast/expressions.h"
 #include "first/ast/statements.h"
 #include "first/ast/types.h"
#include "first/ast/declarations.h"
#include "first/ast/patterns.h"
#include "first/ast/match_case.h"
 #include "first/error_reporter.h"
 #include "first/parser/token.h"
 #include <memory>
 #include <optional>
 #include <unordered_map>
 #include <vector>

 namespace antlr4 {
 class CommonTokenStream;
 }

 namespace first {

 class ErrorReporter;

 namespace parser {

 // Adapter that consumes an ANTLR CommonTokenStream and exposes Token objects
 // for the custom recursive-descent parser.
 class TokenStreamAdapter {
 public:
     TokenStreamAdapter(antlr4::CommonTokenStream& stream,
                        const std::string& filename);

     const Token& current() const { return pendingGt_ ? pendingGtToken_ : current_; }
     const Token& lookahead(std::size_t n);

    void advance();

    // Consume the >> (OpThen) token but leave a synthetic > as the new current token.
    // Used by parsePrimaryType to handle nested generic types like Array<Array<Int>>.
    void splitDoubleGt();

    std::size_t getIndex() const { return index_; }
    void setIndex(std::size_t index);

 private:
    antlr4::CommonTokenStream& stream_;
     std::string filename_;
     std::size_t index_;
     Token current_;
     bool pendingGt_ = false;
     Token pendingGtToken_;

     Token makeTokenFromAntlr(int rawType, const std::string& text,
                              std::size_t line, std::size_t column);
     void refreshCurrent();
 };

 // Custom recursive-descent parser for the First language.
 class FirstParser {
 public:
     FirstParser(TokenStreamAdapter& tokens,
                 first::ErrorReporter& errorReporter,
                 const std::string& filename);

     std::unique_ptr<ast::Program> parseProgram();

 private:
     TokenStreamAdapter& tokens_;
     first::ErrorReporter& errorReporter_;
     std::string filename_;
     std::vector<std::string> pendingAttrs_;  // @[attr, ...] buffered before next decl

     struct PendingSpec {
         bool isEnsures;
         std::unique_ptr<ast::Expr> expr;
         SourceLocation loc;
     };
     std::vector<PendingSpec> pendingSpecs_;  // @[requires(e)/ensures(e)] buffered

     // User-defined infix operators: infixl/infixr N opName := funcName
     struct UserOp {
         std::string funcName;
         int prec;
         bool isLeft; // true = infixl, false = infixr
     };
     std::unordered_map<std::string, UserOp> userOps_;

     // Utility
     const Token& current() const { return tokens_.current(); }
     void advance() { tokens_.advance(); }
     bool match(TokenKind kind);
     bool expect(TokenKind kind, const char* message);

     SourceLocation locCurrent() const { return current().loc; }

     // Top-level constructs
     std::unique_ptr<ast::Program> parseProgramInternal();
     void parseTopLevel(ast::Program& program);
     void parseModuleDecl(ast::Program& program);
     void parseImportDecl(ast::Program& program);
     void parseExportFunctionDecl(ast::Program& program);
     void parseFunctionDecl(ast::Program& program, bool exported, bool isTotal = false,
                            bool isTheorem = false, bool isExample = false);
     void parseAxiomDecl(ast::Program& program, bool exported);
     void parseExternDecl(ast::Program& program);
     void parseClassDecl(ast::Program& program, bool exported);
     void parseInstanceDecl(ast::Program& program, bool exported);
     void parseTacticDecl(ast::Program& program, bool exported);
     void parseMacroDecl(ast::Program& program, bool exported);
    void parseInterfaceDecl(ast::Program& program);
    void parseImplementationDecl(ast::Program& program);
    void parseTypeDecl(ast::Program& program, const std::vector<std::string>& derivedInterfaces = {}, bool isExported = false);
    void parseTypeFunDecl(ast::Program& program, bool isExported = false);
    void parseEffectDecl(ast::Program& program, bool isExported = false);
    void parseMutualBlock(ast::Program& program);
    void parseInfixDecl(bool isLeft);

     // Types
     std::unique_ptr<ast::Type> parseType();
     std::unique_ptr<ast::Type> parseTypeRhs(const std::string& typeName);
     std::unique_ptr<ast::Type> parsePrimaryType();

     // Statements
     std::unique_ptr<ast::Stmt> parseStatement();
     std::unique_ptr<ast::Stmt> parseSigmaDestructStmt();
     std::unique_ptr<ast::ForInStmt> parseForInStmt();
     std::unique_ptr<ast::VariableDecl> parseVarDecl();
     std::unique_ptr<ast::ReturnStmt> parseReturnStmt();
     std::unique_ptr<ast::IfStmt> parseIfStmt();
     std::unique_ptr<ast::AssignmentStmt> parseAssignmentStmt();
     std::unique_ptr<ast::SelectStmt> parseSelectStmt();
     std::unique_ptr<ast::LoopStmt> parseLoopStmt();
     std::unique_ptr<ast::BreakStmt> parseBreakStmt();

     // Expressions (Pratt / precedence climbing)
     std::unique_ptr<ast::Expr> parseExpression();
     std::unique_ptr<ast::Expr> parseUserInfixExpr(int minPrec);
     std::unique_ptr<ast::Expr> parseLogicalOr();
     std::unique_ptr<ast::Expr> parseLogicalAnd();
     std::unique_ptr<ast::Expr> parseEquality();
     std::unique_ptr<ast::Expr> parseComparison();
     std::unique_ptr<ast::Expr> parseRange();
     std::unique_ptr<ast::Expr> parseAdditive();
     std::unique_ptr<ast::Expr> parseMultiplicative();
     std::unique_ptr<ast::Expr> parseUnary();
     std::unique_ptr<ast::Expr> parsePostfix();
     std::unique_ptr<ast::Expr> parsePrimaryExpr();
     std::unique_ptr<ast::Expr> parseBlockExpr();
     std::unique_ptr<ast::Expr> parseIfExpr();
     std::unique_ptr<ast::Expr> parseBranchOrBlock();

     std::unique_ptr<ast::Expr> parseLiteralExpr();
     std::unique_ptr<ast::Expr> parseDoBlockExpr();

     // Pattern matching
     std::unique_ptr<ast::Expr> parseMatchExpr();
     std::unique_ptr<ast::Pattern> parsePattern();

     // Concurrency: select branches (shared by SelectStmt and SelectExpr)
     std::vector<std::unique_ptr<ast::SelectBranch>> parseSelectBranches();

     // Tactic blocks
     std::unique_ptr<ast::TacticBlockExpr> parseTacticBlock(SourceLocation loc);
     std::optional<ast::TacticNode> parseSingleTactic();

     // Helpers
     void reportSyntaxError(const std::string& message,
                            std::size_t length = 1);
     // Scala-like kind: F<_> or F<_, _>. Returns true if parsed, and sets outArity (1, 2, ...).
     // If the closing token is >> (OpThen), sets outConsumedDoubleGt true so caller skips expecting '>'.
     bool parseScalaStyleKind(int& outArity, bool* outConsumedDoubleGt = nullptr);
};

 } // namespace parser
 } // namespace first

