#pragma once

#include "first/ast/node.h"
#include "first/ast/visitor.h"
#include "first/ast/declarations.h"
#include "first/ast/statements.h"
#include <vector>
#include <memory>
#include <string>

namespace first {
namespace ast {

// Top-level program node
class Program : public ASTNode {
public:
    Program(const SourceLocation& location, const std::string& moduleName = "")
        : ASTNode(location), moduleName_(moduleName) {}

    void addFunction(std::unique_ptr<FunctionDecl> func) {
        functions_.push_back(std::move(func));
    }

    void addInteraction(std::unique_ptr<InteractionDecl> interaction) {
        interactions_.push_back(std::move(interaction));
    }

    void addTypeDecl(std::unique_ptr<TypeDecl> typeDecl) {
        typeDecls_.push_back(std::move(typeDecl));
    }

    void addInterface(std::unique_ptr<InterfaceDecl> iface) {
        interfaces_.push_back(std::move(iface));
    }

    void addImplementation(std::unique_ptr<ImplementationDecl> impl) {
        implementations_.push_back(std::move(impl));
    }

    void addImport(std::unique_ptr<ImportDecl> import) {
        imports_.push_back(std::move(import));
    }

    void addClass(std::unique_ptr<ClassDecl> c) { classes_.push_back(std::move(c)); }
    void addInstance(std::unique_ptr<InstanceDecl> i) { instances_.push_back(std::move(i)); }
    void addTacticDecl(std::unique_ptr<TacticDecl> t) { tacticDecls_.push_back(std::move(t)); }
    void addMacro(std::unique_ptr<MacroDecl> m) { macros_.push_back(std::move(m)); }
    const std::vector<std::unique_ptr<MacroDecl>>& getMacros() const { return macros_; }
    void addEffect(std::unique_ptr<EffectDecl> e) { effects_.push_back(std::move(e)); }
    const std::vector<std::unique_ptr<EffectDecl>>& getEffects() const { return effects_; }
    void addGlobalLet(std::unique_ptr<VariableDecl> v) { globalLets_.push_back(std::move(v)); }
    const std::vector<std::unique_ptr<VariableDecl>>& getGlobalLets() const { return globalLets_; }
    
    void setModuleName(const std::string& name) { moduleName_ = name; }
    const std::string& getModuleName() const { return moduleName_; }

    const std::vector<std::unique_ptr<FunctionDecl>>& getFunctions() const { return functions_; }
    const std::vector<std::unique_ptr<InteractionDecl>>& getInteractions() const { return interactions_; }
    const std::vector<std::unique_ptr<TypeDecl>>& getTypeDecls() const { return typeDecls_; }
    const std::vector<std::unique_ptr<InterfaceDecl>>& getInterfaces() const { return interfaces_; }
    const std::vector<std::unique_ptr<ImplementationDecl>>& getImplementations() const { return implementations_; }
    const std::vector<std::unique_ptr<ImportDecl>>& getImports() const { return imports_; }
    const std::vector<std::unique_ptr<ClassDecl>>& getClasses() const { return classes_; }
    const std::vector<std::unique_ptr<InstanceDecl>>& getInstances() const { return instances_; }
    const std::vector<std::unique_ptr<TacticDecl>>& getTacticDecls() const { return tacticDecls_; }
    
    void accept(ASTVisitor& visitor) override {
        visitor.visitProgram(this);
    }
    
    std::string getNodeType() const override { return "Program"; }

private:
    std::string moduleName_;
    std::vector<std::unique_ptr<FunctionDecl>> functions_;
    std::vector<std::unique_ptr<InteractionDecl>> interactions_;
    std::vector<std::unique_ptr<TypeDecl>> typeDecls_;
    std::vector<std::unique_ptr<InterfaceDecl>> interfaces_;
    std::vector<std::unique_ptr<ImplementationDecl>> implementations_;
    std::vector<std::unique_ptr<ImportDecl>> imports_;
    std::vector<std::unique_ptr<ClassDecl>> classes_;
    std::vector<std::unique_ptr<InstanceDecl>> instances_;
    std::vector<std::unique_ptr<TacticDecl>> tacticDecls_;
    std::vector<std::unique_ptr<MacroDecl>> macros_;
    std::vector<std::unique_ptr<EffectDecl>> effects_;
    std::vector<std::unique_ptr<VariableDecl>> globalLets_;
};

} // namespace ast
} // namespace first
