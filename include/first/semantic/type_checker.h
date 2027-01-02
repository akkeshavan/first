#pragma once

#include "first/ast/node.h"
#include "first/ast/expressions.h"
#include "first/ast/statements.h"
#include "first/ast/types.h"
#include "first/ast/patterns.h"
#include "first/ast/program.h"
#include "first/proof/proof_term.h"
#include "first/semantic/symbol_table.h"
#include "first/error_reporter.h"
#include "first/source_location.h"
#include <functional>
#include <map>
#include <memory>
#include <set>
#include <string>
#include <unordered_map>

namespace first {
namespace semantic {

class ModuleResolver;

// Type checker for semantic analysis
class TypeChecker {
public:
    TypeChecker(ErrorReporter& errorReporter)
        : errorReporter_(errorReporter)
        , symbolTable_()
        , moduleResolver_(nullptr)
        , currentProgram_(nullptr) {}

    void setModuleResolver(ModuleResolver* resolver) { moduleResolver_ = resolver; }
    void setStrictEffects(bool strict) { strictEffects_ = strict; }
    
    // Maps (1-based line, 1-based col) → hover text for every inferred expression.
    // Populated during check(); valid until the TypeChecker is destroyed.
    using HoverIndex = std::map<std::pair<size_t, size_t>, std::string>;
    const HoverIndex& getHoverIndex() const { return hoverIndex_; }

    // Human-readable representation of a type (e.g. "Int", "function(Int) -> Bool").
    static std::string typeToString(ast::Type* type);

    // Main entry point: type check a program
    bool check(ast::Program* program);

    // Type inference: infer the type of an expression
    ast::Type* inferType(ast::Expr* expr);

    // Type checking: check if expression has expected type
    bool checkType(ast::Expr* expr, ast::Type* expectedType);
    
    // Check if two types are equal
    bool typesEqual(ast::Type* type1, ast::Type* type2);
    
    // Check if a type is assignable to another (subtyping)
    bool isAssignable(ast::Type* from, ast::Type* to);
    
    // Type copying helper (creates a deep copy of a type) - public for testing
    std::unique_ptr<ast::Type> copyType(ast::Type* type);

    // Returns the numeric universe level of a type for consistency checks.
    // Primitive types → 0; Type N → N+1; unknown/variable → -1.
    static int getUniverseLevelOf(ast::Type* type);
    
    // Function signature matching - public for testing
    bool matchFunctionSignature(ast::FunctionDecl* func, const std::vector<ast::Type*>& argTypes);
    bool matchFunctionSignature(ast::InteractionDecl* interaction, const std::vector<ast::Type*>& argTypes);
    // Same parameter types (for redefinition check)
    bool sameParameterTypes(ast::FunctionDecl* a, ast::FunctionDecl* b);

    // Effect metadata (for IR generator to implement withHandler dispatch)
    const std::unordered_map<std::string, std::vector<std::string>>& getEffectDecls() const { return effectDecls_; }
    const std::unordered_map<std::string, std::string>& getEffectOpMap() const { return effectOpMap_; }

private:
    ErrorReporter& errorReporter_;
    SymbolTable symbolTable_;
    ModuleResolver* moduleResolver_;
    ast::Program* currentProgram_;
    HoverIndex hoverIndex_;

    // Type declarations: type Name = ... (alias or sum type)
    std::map<std::string, ast::Type*> typeDecls_;
    // For generic types (e.g. List<T>): type name -> type parameter names
    std::map<std::string, std::vector<std::string>> typeDeclParams_;
    // For indexed types (e.g. Vect<T, n: Int>): type name -> nat param names
    std::map<std::string, std::vector<std::string>> typeDeclNatParams_;
    // Type-level functions (typefun): name -> (nat param names, body type)
    struct TypeFunEntry { std::vector<std::string> natParams; ast::Type* body; };
    std::map<std::string, TypeFunEntry> typeFunDecls_;
    // Constructor name -> ADT type (for constructor call type-checking)
    std::map<std::string, ast::ADTType*> constructorToADT_;
    // Current function/interaction being type-checked (for generic constraint context)
    ast::FunctionDecl* currentFunction_ = nullptr;
    ast::InteractionDecl* currentInteraction_ = nullptr;
    int loopDepth_ = 0; // depth of nested loop { } blocks
    // Owned copy of match expression return type (body types can point into exited scope)
    std::unique_ptr<ast::Type> matchReturnType_;
    // Substituted return types for generic function calls (so inferred type is concrete, e.g. List<Int> not List<T>)
    std::vector<std::unique_ptr<ast::Type>> substitutedReturnTypes_;
    // Names of @[simp]-marked lemmas (registered during checkFunction, used by simp tactic)
    std::vector<std::string> simpLemmaNames_;
    // Proof term assembled by the last tactic block; set when all goals close via continuations.
    std::unique_ptr<proof::ProofTerm> currentProofTerm_;
    // Type class registries
    std::unordered_map<std::string, ast::ClassDecl*> classRegistry_;
    std::unordered_map<std::string, ast::InstanceDecl*> instanceRegistry_; // key: "ClassName_TypeArgStr"
    // User-defined tactic registry: tactic name -> decl (pointer stable for program lifetime)
    std::unordered_map<std::string, const ast::TacticDecl*> tacticRegistry_;
    // Algebraic effect registries (Phase 1 — effect row tracking)
    // effectName -> list of operation names it declares
    std::unordered_map<std::string, std::vector<std::string>> effectDecls_;
    // opName -> effectName (reverse lookup: which effect owns this op?)
    std::unordered_map<std::string, std::string> effectOpMap_;
    // current interaction's declared effect row; empty = unrestricted
    std::vector<std::string> currentEffectRow_;
    // Owned InteractionDecl nodes synthesised for effect operations (extern signatures)
    std::vector<std::unique_ptr<ast::InteractionDecl>> effectOpDecls_;
    // Global let bindings: name → declared/inferred type (for inferVariable lookup)
    std::unordered_map<std::string, ast::Type*> globalLetTypes_;
    // Names of recursive functions in the current program that lack @[total] / 'total function'.
    // Theorems may not call these: calling a potentially-looping function breaks soundness.
    std::set<std::string> nonTotalRecursiveFns_;

    // Path-sensitive conditions accumulated during statement/expression checking.
    // Each entry is an AST expression (boolean-valued) known to hold at the current
    // program point, optionally negated.
    struct PathCond { ast::Expr* expr; bool negated; };
    std::vector<PathCond> pathConditions_;

    // --strict mode: bare interaction (no effect row) is an error
    bool strictEffects_ = false;
    // row size warning threshold
    static constexpr int kEffectRowWarnThreshold = 3;
    // Maps FunctionDecl* (instance method) -> mangled IR name
    std::map<ast::FunctionDecl*, std::string> instanceMangledNames_;

    // Eq, Ord, Iterator: check if a type has an implementation of the given interface
    bool typeImplementsInterface(ast::Type* type, const std::string& interfaceName);
    // Return the function name bound to interface member (e.g. "eq" for Eq, "compare" for Ord), or empty if none
    std::string getImplementationMemberFunctionName(ast::Type* type, const std::string& interfaceName, const std::string& memberName);

    // Resolve ParameterizedType to expanded type by substituting type decl body (for user-defined generics)
    std::unique_ptr<ast::Type> resolveParameterizedType(ast::ParameterizedType* type);
    // Substitute type parameters in a type (GenericType -> replacement)
    std::unique_ptr<ast::Type> substituteType(ast::Type* type,
        const std::map<std::string, ast::Type*>& substitutions);
    
    // Helper methods
    void registerEffects(ast::Program* program);
    void checkProgram(ast::Program* program);
    void checkFunction(ast::FunctionDecl* func);
    void checkInteraction(ast::InteractionDecl* interaction);
    void checkImplementation(ast::ImplementationDecl* impl);
    void checkClassDecl(ast::ClassDecl* cls);
    void checkInstanceDecl(ast::InstanceDecl* inst);
    void checkStatement(ast::Stmt* stmt);
    void pushPathConds(ast::Expr* cond, bool negated);
    ast::Type* inferExpression(ast::Expr* expr);
    ast::Type* inferLiteral(ast::LiteralExpr* expr);
    ast::Type* inferBinary(ast::BinaryExpr* expr);
    ast::Type* inferUnary(ast::UnaryExpr* expr);
    ast::Type* inferVariable(ast::VariableExpr* expr);
    ast::Type* inferFunctionCall(ast::FunctionCallExpr* expr);
    ast::Type* inferStdlibCall(ast::FunctionCallExpr* expr);  // Phase 7.3: built-in stdlib
    ast::Type* inferConstructor(ast::ConstructorExpr* expr);
    ast::Type* inferMatch(ast::MatchExpr* expr);
    ast::Type* inferArrayLiteral(ast::ArrayLiteralExpr* expr);
    ast::Type* inferArrayIndex(ast::ArrayIndexExpr* expr);
    ast::Type* inferRecordLiteral(ast::RecordLiteralExpr* expr);
    // Dependent record helpers
    ast::RecordType* resolveToRecordType(ast::Type* t);
    bool recordTypeHasNatVarFields(ast::RecordType* rec);
    void checkDependentRecordLiteral(ast::RecordLiteralExpr* lit,
                                     ast::RecordType* declType,
                                     const SourceLocation& loc);
    ast::Type* inferFieldAccess(ast::FieldAccessExpr* expr);
    ast::Type* inferMethodCall(ast::MethodCallExpr* expr);
    ast::Type* inferBlockExpr(ast::BlockExpr* expr);
    ast::Type* inferIfExpr(ast::IfExpr* expr);
    ast::Type* inferRangeExpr(ast::RangeExpr* expr);
    ast::Type* inferPropagateExpr(ast::PropagateExpr* expr);
    ast::Type* inferByExpr(ast::ByExpr* expr);

    // For for-in: get element type if iterable (Range -> Int, Array<T> -> T)
    ast::Type* getIterableElementType(ast::Expr* iterable);

    // Bind variables introduced by a pattern (for match case body type-checking)
    void bindPatternVariables(ast::Pattern* pattern, ast::Type* matchedType);

    // Type checking helpers
    bool checkExpression(ast::Expr* expr, ast::Type* expectedType);
    
    // Generic functions: every type parameter must appear in at least one parameter type
    // (no separate generic used only in return type)
    void collectTypeParamNamesInType(ast::Type* type, std::set<std::string>& out);
    void checkGenericParamsAppearInParameterTypes(ast::FunctionDecl* func);
    void checkGenericParamsAppearInParameterTypes(ast::InteractionDecl* interaction);

    // ArrayBuf is mutable and only allowed in interactions
    bool typeContainsArrayBuf(ast::Type* type);

    // Proof obligation: statically discharge a refinement predicate against an RHS expression.
    // Reports an error if the predicate is demonstrably false for the given value.
    void dischargeRefinement(ast::RefinementType* refType, ast::Expr* rhs, const SourceLocation& loc);

    // Returns true if `from`'s predicate implies `to`'s predicate via Z3 (UNSAT of from ∧ ¬to).
    bool checkRefinementImplication(ast::RefinementType* from, ast::RefinementType* to);

    // Resolve a declared type (possibly a GenericType alias) to a RefinementType, or null.
    ast::RefinementType* resolveToRefinementType(ast::Type* type);

    // Termination checking for 'total function' declarations (structural decreasing)
    void checkTermination(ast::FunctionDecl* func);

    // Nat helpers for dependent types (Vec<T,n>, Fin<n>, and any indexed ParameterizedType)
    std::string getNatArg(ast::Type* t);
    // Find the first $nat_var: name in any arg position of any ParameterizedType
    std::string firstNatVarName(ast::Type* t);
    int64_t evalNat(const std::string& natStr, const std::map<std::string, int64_t>& subst);
    // Canonical form for a nat expression; natsEqual uses it to handle n+0==n, m+n==n+m, etc.
    bool natsEqual(const std::string& a, const std::string& b,
                   const std::map<std::string, int64_t>& subst);
    void buildNatSubst(ast::Type* paramType, ast::Type* actualType,
                       std::map<std::string, int64_t>& subst);
    std::unique_ptr<ast::Type> applyNatSubst(ast::Type* type,
                                              const std::map<std::string, int64_t>& subst);
    // Symbolic nat subst: bind $nat_var:n -> $nat_ref:k (variable reference)
    std::unique_ptr<ast::Type> applySymbolicNatSubst(
        ast::Type* type, const std::map<std::string, std::string>& symSubst);
    // Termination helpers
    ast::DecreasingStmt* findDecreasingInBody(
        const std::vector<std::unique_ptr<ast::Stmt>>& body);

    // Higher-kinded types: get type constructor name (for ParameterizedType or GenericType)
    static std::string getTypeConstructorName(ast::Type* type);
    ast::InterfaceDecl* findInterface(const std::string& name);

    // Error reporting helpers
    void reportTypeError(const SourceLocation& loc, 
                        const std::string& message,
                        ast::Type* actualType = nullptr,
                        ast::Type* expectedType = nullptr);
    
    // Type creation helpers
    std::unique_ptr<ast::Type> createPrimitiveType(ast::PrimitiveType::Kind kind);
    std::unique_ptr<ast::Type> createIntType();
    std::unique_ptr<ast::Type> createFloatType();
    std::unique_ptr<ast::Type> createBoolType();
    std::unique_ptr<ast::Type> createStringType();
    std::unique_ptr<ast::Type> createCharType();
    std::unique_ptr<ast::Type> createUnitType();
    std::unique_ptr<ast::Type> createNullType();
    std::unique_ptr<ast::Type> createArrayBufType();
    std::unique_ptr<ast::Type> createArrayType(std::unique_ptr<ast::Type> elementType);
    std::unique_ptr<ast::Type> createFunctionType(
        std::vector<std::unique_ptr<ast::Type>> paramTypes,
        std::unique_ptr<ast::Type> returnType,
        bool isInteraction = false
    );

    // ---- Tactic proof state ----
    struct TacticHyp {
        std::string name;
        std::unique_ptr<ast::Type> type;
    };
    struct ProofGoal {
        std::vector<TacticHyp> hyps;
        std::unique_ptr<ast::Type> target;
        // Called with the proof term when this goal is closed; null = no term tracking.
        proof::ProofCont cont;
        ast::Type* findHyp(const std::string& n) const {
            for (auto& h : hyps) if (h.name == n) return h.type.get();
            return nullptr;
        }
    };
    ast::Type* inferTacticBlockExpr(ast::TacticBlockExpr* expr);
    void processTactic(const ast::TacticNode& tac,
                       std::vector<ProofGoal>& goals,
                       const SourceLocation& blockLoc);
};

} // namespace semantic
} // namespace first
