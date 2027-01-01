#pragma once

#include "first/ast/node.h"
#include "first/ast/visitor.h"
#include "first/ast/types.h"
#include "first/ast/expressions.h"
#include "first/ast/statements.h"
#include <string>
#include <vector>
#include <memory>
#include <algorithm>

namespace first {
namespace ast {

// Forward declarations
class Stmt;
class Parameter;

// Kind of a type parameter: * (concrete type), * -> * (type constructor), or Univ (universe variable)
enum class GenericParamKind {
    Star,         // default: type parameter stands for a type (e.g. Int, List<Int>)
    StarArrowStar, // higher-kinded: parameter stands for a type constructor (e.g. List, Option)
    Univ,         // universe variable: erased at runtime (e.g. u: Univ)
    PropSort      // proposition type: proof-irrelevant, erased at runtime (e.g. P: Prop)
};

// Generic parameter with optional interface constraint (e.g. T : Eq) or Scala-like kind (e.g. F<_>, F<_, _>)
struct GenericParam {
    std::string name;
    std::string constraint;    // interface name when kind is Star; empty when higher-kinded or Univ
    std::string universeLevel; // numeric level or variable name when T: Type N (empty = unconstrained)
    GenericParamKind kind = GenericParamKind::Star;
    // For higher-kinded params: number of type arguments (F<_> => 1, F<_, _> => 2). Default 1.
    int kindArity = 1;

    bool isHigherKinded() const { return kind == GenericParamKind::StarArrowStar; }
    bool isUniv() const { return kind == GenericParamKind::Univ; }
};

// Function parameter
class Parameter : public ASTNode {
public:
    Parameter(const SourceLocation& location, 
              const std::string& name,
              std::unique_ptr<Type> type)
        : ASTNode(location), name_(name), type_(std::move(type)) {}

    const std::string& getName() const { return name_; }
    Type* getType() const { return type_.get(); }
    
    void accept(ASTVisitor& visitor) override {
        // Parameters don't need visitor methods yet
        (void)visitor;
    }
    
    std::string getNodeType() const override { return "Parameter"; }

private:
    std::string name_;
    std::unique_ptr<Type> type_;
};

// Function declaration
class FunctionDecl : public ASTNode {
public:
    FunctionDecl(const SourceLocation& location,
                 const std::string& name,
                 std::vector<GenericParam> genericParams,
                 std::vector<std::unique_ptr<Parameter>> parameters,
                 std::unique_ptr<Type> returnType,
                 std::vector<std::unique_ptr<Stmt>> body,
                 bool isExported = false,
                 bool isExtern = false)
        : ASTNode(location), name_(name), genericParams_(std::move(genericParams)),
          parameters_(std::move(parameters)), returnType_(std::move(returnType)),
          body_(std::move(body)), isExported_(isExported), isExtern_(isExtern) {}

    const std::string& getName() const { return name_; }
    const std::vector<GenericParam>& getGenericParams() const { return genericParams_; }
    std::vector<std::string> getGenericParamNames() const {
        std::vector<std::string> names;
        for (const auto& p : genericParams_) names.push_back(p.name);
        return names;
    }
    const std::vector<std::unique_ptr<Parameter>>& getParameters() const { return parameters_; }
    Type* getReturnType() const { return returnType_.get(); }
    const std::vector<std::unique_ptr<Stmt>>& getBody() const { return body_; }
    bool isSignature() const { return body_.empty(); }
    bool isExported() const { return isExported_; }
    bool isExtern() const { return isExtern_; }
    bool isTotal() const { return isTotal_; }
    void setTotal(bool v) { isTotal_ = v; }
    bool isTheorem() const { return isTheorem_; }
    void setTheorem(bool v) { isTheorem_ = v; }
    bool isAxiom() const { return isAxiom_; }
    void setAxiom(bool v) { isAxiom_ = v; if (v) isTheorem_ = true; }

    void addAttribute(const std::string& attr) { attributes_.push_back(attr); }
    bool hasAttribute(const std::string& attr) const {
        return std::find(attributes_.begin(), attributes_.end(), attr) != attributes_.end();
    }
    const std::vector<std::string>& getAttributes() const { return attributes_; }

    // Spec annotations: @[requires(expr)] / @[ensures(expr)]
    struct SpecExpr {
        std::unique_ptr<Expr> expr;
        SourceLocation loc;
    };
    void addRequires(std::unique_ptr<Expr> e, SourceLocation loc) {
        requires_.push_back({std::move(e), loc});
    }
    void addEnsures(std::unique_ptr<Expr> e, SourceLocation loc) {
        ensures_.push_back({std::move(e), loc});
    }
    const std::vector<SpecExpr>& getRequires() const { return requires_; }
    const std::vector<SpecExpr>& getEnsures() const { return ensures_; }
    bool hasSpecs() const { return !requires_.empty() || !ensures_.empty(); }

    // Class constraints: [Show<A>] on a generic function parameter
    struct ClassConstraint {
        std::string className;
        std::vector<std::string> typeArgs;
    };
    void addConstraint(ClassConstraint c) { constraints_.push_back(std::move(c)); }
    const std::vector<ClassConstraint>& getConstraints() const { return constraints_; }

    void accept(ASTVisitor& visitor) override {
        visitor.visitFunctionDecl(this);
    }

    std::string getNodeType() const override { return "FunctionDecl"; }

private:
    std::string name_;
    std::vector<GenericParam> genericParams_;
    std::vector<std::unique_ptr<Parameter>> parameters_;
    std::unique_ptr<Type> returnType_;
    std::vector<std::unique_ptr<Stmt>> body_;
    bool isExported_;
    bool isExtern_;
    bool isTotal_ = false;
    bool isTheorem_ = false;
    bool isAxiom_ = false;
    std::vector<std::string> attributes_;
    std::vector<ClassConstraint> constraints_;
    std::vector<SpecExpr> requires_;
    std::vector<SpecExpr> ensures_;
};

// Effect operation signature (inside an effect declaration)
struct EffectOperation {
    SourceLocation loc;
    std::string name;
    std::vector<std::unique_ptr<Parameter>> params;
    std::unique_ptr<Type> returnType;
};

// effect Name { op(params) -> RetType; ... }
class EffectDecl : public ASTNode {
public:
    EffectDecl(const SourceLocation& location,
               const std::string& name,
               std::vector<EffectOperation> operations,
               bool isExported = false)
        : ASTNode(location), name_(name),
          operations_(std::move(operations)), isExported_(isExported) {}

    const std::string& getName() const { return name_; }
    const std::vector<EffectOperation>& getOperations() const { return operations_; }
    bool isExported() const { return isExported_; }

    void accept(ASTVisitor& visitor) override { visitor.visitEffectDecl(this); }
    std::string getNodeType() const override { return "EffectDecl"; }

private:
    std::string name_;
    std::vector<EffectOperation> operations_;
    bool isExported_;
};

// Interaction declaration
class InteractionDecl : public ASTNode {
public:
    InteractionDecl(const SourceLocation& location,
                    const std::string& name,
                    std::vector<GenericParam> genericParams,
                    std::vector<std::unique_ptr<Parameter>> parameters,
                    std::unique_ptr<Type> returnType,
                    std::vector<std::unique_ptr<Stmt>> body,
                    bool isExported = false,
                    bool isExtern = false)
        : ASTNode(location), name_(name), genericParams_(std::move(genericParams)),
          parameters_(std::move(parameters)), returnType_(std::move(returnType)),
          body_(std::move(body)), isExported_(isExported), isExtern_(isExtern) {}

    const std::string& getName() const { return name_; }
    const std::vector<GenericParam>& getGenericParams() const { return genericParams_; }
    std::vector<std::string> getGenericParamNames() const {
        std::vector<std::string> names;
        for (const auto& p : genericParams_) names.push_back(p.name);
        return names;
    }
    const std::vector<std::unique_ptr<Parameter>>& getParameters() const { return parameters_; }
    Type* getReturnType() const { return returnType_.get(); }
    const std::vector<std::unique_ptr<Stmt>>& getBody() const { return body_; }
    bool isSignature() const { return body_.empty(); }
    bool isExported() const { return isExported_; }
    bool isExtern() const { return isExtern_; }

    // Effect row: names of declared effects this interaction is restricted to.
    // Empty means unrestricted (bare `interaction`).
    void setEffectRow(std::vector<std::string> row) { effectRow_ = std::move(row); }
    const std::vector<std::string>& getEffectRow() const { return effectRow_; }
    bool hasEffectRow() const { return !effectRow_.empty(); }
    // Called by type checker to strip resolved effect names from genericParams_
    void setGenericParamsFiltered(std::vector<GenericParam> params) { genericParams_ = std::move(params); }

    // Typed effect row: each entry records the effect name and optional type argument
    // (e.g. State<BankState> → name="State", typeArg="BankState").
    struct EffectRef {
        std::string name;
        std::string typeArg; // empty if not parameterized
    };
    void addTypedEffect(EffectRef e) { typedEffectRow_.push_back(std::move(e)); }
    const std::vector<EffectRef>& getTypedEffectRow() const { return typedEffectRow_; }

    // Spec annotations: @[requires(expr)] / @[ensures(expr)]
    struct SpecExpr {
        std::unique_ptr<Expr> expr;
        SourceLocation loc;
    };
    void addRequires(std::unique_ptr<Expr> e, SourceLocation loc) {
        requires_.push_back({std::move(e), loc});
    }
    void addEnsures(std::unique_ptr<Expr> e, SourceLocation loc) {
        ensures_.push_back({std::move(e), loc});
    }
    const std::vector<SpecExpr>& getRequires() const { return requires_; }
    const std::vector<SpecExpr>& getEnsures() const { return ensures_; }
    bool hasSpecs() const { return !requires_.empty() || !ensures_.empty(); }

    void accept(ASTVisitor& visitor) override {
        visitor.visitInteractionDecl(this);
    }

    std::string getNodeType() const override { return "InteractionDecl"; }

private:
    std::string name_;
    std::vector<GenericParam> genericParams_;
    std::vector<std::unique_ptr<Parameter>> parameters_;
    std::unique_ptr<Type> returnType_;
    std::vector<std::unique_ptr<Stmt>> body_;
    bool isExported_;
    bool isExtern_;
    std::vector<std::string> effectRow_; // empty = unrestricted
    std::vector<EffectRef> typedEffectRow_;
    std::vector<SpecExpr> requires_;
    std::vector<SpecExpr> ensures_;
};

// Type declaration: type Name = Type; or type Name<T,...> = Type; (alias or sum type)
// May have #derive(ToString, Eq, Ord) to generate implementations.
class TypeDecl : public ASTNode {
public:
    TypeDecl(const SourceLocation& location,
             const std::string& typeName,
             std::unique_ptr<Type> type,
             bool isExported = false,
             std::vector<std::string> typeParams = {},
             std::vector<std::string> derivedInterfaces = {},
             std::vector<std::string> natParams = {},
             bool isTypeFun = false)
        : ASTNode(location), typeName_(typeName), type_(std::move(type)),
          isExported_(isExported), typeParams_(std::move(typeParams)),
          derivedInterfaces_(std::move(derivedInterfaces)),
          natParams_(std::move(natParams)), isTypeFun_(isTypeFun) {}

    const std::string& getTypeName() const { return typeName_; }
    Type* getType() const { return type_.get(); }
    const std::vector<std::string>& getTypeParams() const { return typeParams_; }
    const std::vector<std::string>& getNatParams() const { return natParams_; }
    bool isNatParam(const std::string& name) const {
        for (const auto& p : natParams_) if (p == name) return true;
        return false;
    }
    bool isGeneric() const { return !typeParams_.empty(); }
    const std::vector<std::string>& getDerivedInterfaces() const { return derivedInterfaces_; }
    void setDerivedInterfaces(std::vector<std::string> v) { derivedInterfaces_ = std::move(v); }
    bool derives(const std::string& iface) const {
        for (const auto& d : derivedInterfaces_) if (d == iface) return true;
        return false;
    }

    bool isExported() const { return isExported_; }
    bool isTypeFun() const { return isTypeFun_; }

    void accept(ASTVisitor& visitor) override {
        visitor.visitTypeDecl(this);
    }

    std::string getNodeType() const override { return "TypeDecl"; }

private:
    std::string typeName_;
    std::unique_ptr<Type> type_;
    bool isExported_;
    std::vector<std::string> typeParams_;
    std::vector<std::string> derivedInterfaces_;
    std::vector<std::string> natParams_;
    bool isTypeFun_ = false;
};

// Interface member: name and type (e.g. show: function(T) -> String)
class InterfaceMember {
public:
    InterfaceMember(const SourceLocation& location,
                    const std::string& name,
                    std::unique_ptr<Type> type)
        : location_(location), name_(name), type_(std::move(type)) {}

    const SourceLocation& getLocation() const { return location_; }
    const std::string& getName() const { return name_; }
    Type* getType() const { return type_.get(); }

private:
    SourceLocation location_;
    std::string name_;
    std::unique_ptr<Type> type_;
};

// Interface declaration (typeclass-style): interface Name<T> { ... } or interface Name<F : * -> *> { ... }
class InterfaceDecl : public ASTNode {
public:
    InterfaceDecl(const SourceLocation& location,
                  const std::string& name,
                  std::vector<GenericParam> genericParams,
                  std::vector<std::unique_ptr<InterfaceMember>> members)
        : ASTNode(location), name_(name), genericParams_(std::move(genericParams)),
          members_(std::move(members)) {}

    const std::string& getName() const { return name_; }
    const std::vector<GenericParam>& getGenericParams() const { return genericParams_; }
    const std::vector<std::unique_ptr<InterfaceMember>>& getMembers() const { return members_; }

    InterfaceMember* getMember(const std::string& name) const {
        for (const auto& m : members_) {
            if (m->getName() == name) return m.get();
        }
        return nullptr;
    }

    void accept(ASTVisitor& visitor) override {
        visitor.visitInterfaceDecl(this);
    }

    std::string getNodeType() const override { return "InterfaceDecl"; }

private:
    std::string name_;
    std::vector<GenericParam> genericParams_;
    std::vector<std::unique_ptr<InterfaceMember>> members_;
};

// Implementation member: name = expression (method implementation)
class ImplementationMember {
public:
    ImplementationMember(const SourceLocation& location,
                         const std::string& name,
                         std::unique_ptr<Expr> value)
        : location_(location), name_(name), value_(std::move(value)) {}

    const SourceLocation& getLocation() const { return location_; }
    const std::string& getName() const { return name_; }
    Expr* getValue() const { return value_.get(); }

private:
    SourceLocation location_;
    std::string name_;
    std::unique_ptr<Expr> value_;
};

// Implementation declaration: implementation Interface<Type> { member = value; ... }
class ImplementationDecl : public ASTNode {
public:
    ImplementationDecl(const SourceLocation& location,
                       const std::string& interfaceName,
                       std::vector<std::unique_ptr<Type>> typeArgs,
                       std::vector<std::unique_ptr<ImplementationMember>> members)
        : ASTNode(location), interfaceName_(interfaceName), typeArgs_(std::move(typeArgs)),
          members_(std::move(members)) {}

    const std::string& getInterfaceName() const { return interfaceName_; }
    const std::vector<std::unique_ptr<Type>>& getTypeArgs() const { return typeArgs_; }
    const std::vector<std::unique_ptr<ImplementationMember>>& getMembers() const { return members_; }

    ImplementationMember* getMember(const std::string& name) const {
        for (const auto& m : members_) {
            if (m->getName() == name) return m.get();
        }
        return nullptr;
    }

    void accept(ASTVisitor& visitor) override {
        visitor.visitImplementationDecl(this);
    }

    std::string getNodeType() const override { return "ImplementationDecl"; }

private:
    std::string interfaceName_;
    std::vector<std::unique_ptr<Type>> typeArgs_;
    std::vector<std::unique_ptr<ImplementationMember>> members_;
};

// Import declaration
class ImportDecl : public ASTNode {
public:
    enum class ImportKind {
        All,        // import * "module"
        Specific,   // import { a, b, c } "module"
        Default     // import "module"
    };
    
    ImportDecl(const SourceLocation& location,
               ImportKind kind,
               const std::string& moduleName,
               std::vector<std::string> symbols = {})
        : ASTNode(location), kind_(kind), moduleName_(moduleName), symbols_(std::move(symbols)) {}
    
    ImportKind getKind() const { return kind_; }
    const std::string& getModuleName() const { return moduleName_; }
    const std::vector<std::string>& getSymbols() const { return symbols_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitImportDecl(this);
    }
    
    std::string getNodeType() const override { return "ImportDecl"; }

private:
    ImportKind kind_;
    std::string moduleName_;
    std::vector<std::string> symbols_; // For Specific imports
};

// Type class declaration: class Name<A> { function methods; }
class ClassDecl : public ASTNode {
public:
    ClassDecl(const SourceLocation& location,
              const std::string& name,
              std::vector<std::string> typeParams,
              std::vector<std::unique_ptr<FunctionDecl>> methods,
              bool isExported = false,
              std::string parentClass = "",
              std::vector<std::string> parentTypeArgs = {})
        : ASTNode(location), name_(name), typeParams_(std::move(typeParams)),
          methods_(std::move(methods)), isExported_(isExported),
          parentClass_(std::move(parentClass)), parentTypeArgs_(std::move(parentTypeArgs)) {}

    const std::string& getName() const { return name_; }
    const std::vector<std::string>& getTypeParams() const { return typeParams_; }
    const std::vector<std::unique_ptr<FunctionDecl>>& getMethods() const { return methods_; }
    bool isExported() const { return isExported_; }
    const std::string& getParentClass() const { return parentClass_; }
    const std::vector<std::string>& getParentTypeArgs() const { return parentTypeArgs_; }
    bool hasParent() const { return !parentClass_.empty(); }

    FunctionDecl* getMethod(const std::string& n) const {
        for (const auto& m : methods_) if (m && m->getName() == n) return m.get();
        return nullptr;
    }

    void accept(ASTVisitor& visitor) override { (void)visitor; }
    std::string getNodeType() const override { return "ClassDecl"; }

private:
    std::string name_;
    std::vector<std::string> typeParams_;
    std::vector<std::unique_ptr<FunctionDecl>> methods_;
    bool isExported_;
    std::string parentClass_;
    std::vector<std::string> parentTypeArgs_;
};

// Type class instance: instance ClassName<ConcreteType> { function methods { body; } }
class InstanceDecl : public ASTNode {
public:
    InstanceDecl(const SourceLocation& location,
                 const std::string& className,
                 std::vector<std::unique_ptr<Type>> typeArgs,
                 std::vector<std::unique_ptr<FunctionDecl>> methods,
                 bool isExported = false)
        : ASTNode(location), className_(className), typeArgs_(std::move(typeArgs)),
          methods_(std::move(methods)), isExported_(isExported) {}

    const std::string& getClassName() const { return className_; }
    const std::vector<std::unique_ptr<Type>>& getTypeArgs() const { return typeArgs_; }
    const std::vector<std::unique_ptr<FunctionDecl>>& getMethods() const { return methods_; }
    bool isExported() const { return isExported_; }

    FunctionDecl* getMethod(const std::string& n) const {
        for (const auto& m : methods_) if (m && m->getName() == n) return m.get();
        return nullptr;
    }

    void accept(ASTVisitor& visitor) override { (void)visitor; }
    std::string getNodeType() const override { return "InstanceDecl"; }

private:
    std::string className_;
    std::vector<std::unique_ptr<Type>> typeArgs_;
    std::vector<std::unique_ptr<FunctionDecl>> methods_;
    bool isExported_;
};

// TacticDecl: a user-defined tactic macro.
// tactic Name { tac1; tac2; ... }
class TacticDecl {
public:
    TacticDecl(std::string name, std::vector<TacticNode> body, bool exported = false)
        : name_(std::move(name)), body_(std::move(body)), exported_(exported) {}
    const std::string& getName() const { return name_; }
    const std::vector<TacticNode>& getBody() const { return body_; }
    bool isExported() const { return exported_; }
private:
    std::string name_;
    std::vector<TacticNode> body_;
    bool exported_;
};

// Macro declaration: macro name($param1, ...) -> Syntax { body }
// The body is evaluated at compile time by the MacroExpander interpreter.
// Params are implicitly typed as Syntax; the body must return a Syntax value.
class MacroDecl : public ASTNode {
public:
    MacroDecl(const SourceLocation& loc, std::string name,
              std::vector<std::string> params,
              std::unique_ptr<Expr> body,
              bool exported)
        : ASTNode(loc), name_(std::move(name)), params_(std::move(params)),
          body_(std::move(body)), exported_(exported) {}

    const std::string& getName() const { return name_; }
    const std::vector<std::string>& getParams() const { return params_; }
    Expr* getBody() const { return body_.get(); }
    bool isExported() const { return exported_; }

    void accept(ASTVisitor& visitor) override { (void)visitor; }
    std::string getNodeType() const override { return "MacroDecl"; }

private:
    std::string name_;
    std::vector<std::string> params_;
    std::unique_ptr<Expr> body_;
    bool exported_;
};

} // namespace ast
} // namespace first
