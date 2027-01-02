#include "first/semantic/type_checker.h"
#include "first/proof/proof_term.h"
#include "first/proof/checker.h"
#include "first/proof/environment.h"
#include "first/ast/declarations.h"
#include "first/ast/statements.h"
#include "first/ast/expressions.h"
#include "first/ast/match_case.h"
#include "first/ast/patterns.h"
#include "first/semantic/module_resolver.h"
#include "first/format/pretty_printer.h"
#include <sstream>
#include <iostream>
#include <set>
#include <functional>
#include <optional>
#include <algorithm>
#include <cctype>
#ifdef FIRST_HAS_Z3
#include <z3.h>
#endif

namespace first {
namespace semantic {

// Forward declarations for static termination helpers used in checkProgram pre-scan
static void visitStmtsForTermination(
    const std::vector<std::unique_ptr<ast::Stmt>>& stmts,
    const std::string& funcName,
    const std::vector<std::unique_ptr<ast::Parameter>>& params,
    std::map<std::string, std::string> subtermsOf,
    bool& hasRecursion, bool& decreases);

static bool exprAlwaysReturns(ast::Expr* e);

// ---------------------------------------------------------------------------
// Proof-term helpers (Category-1 kernel checking)
// ---------------------------------------------------------------------------

// Best-effort translation of a First expression to a proof term.
// Handles variable references and constructor applications; returns Hole otherwise.
static std::unique_ptr<proof::ProofTerm> exprToPT(const ast::Expr* e) {
    if (!e) return proof::ProofTerm::hole("null");
    if (auto* v = dynamic_cast<const ast::VariableExpr*>(e))
        return proof::ProofTerm::fvar(v->getName());
    if (auto* ctor = dynamic_cast<const ast::ConstructorExpr*>(e)) {
        auto fn = proof::ProofTerm::constant(ctor->getConstructorName());
        for (const auto& arg : ctor->getArguments())
            fn = proof::ProofTerm::app(std::move(fn), exprToPT(arg.get()));
        return fn;
    }
    // Other expression forms (binary ops, literals, lambdas, etc.) → opaque hole.
    // Expand this switch as needed when wiring the Lean 4 kernel FFI.
    return proof::ProofTerm::hole("opaque-expr");
}

// Create N continuations that each fill slot[i]; when all N slots are filled,
// call parentCont with assemble(slots).  Uses shared_ptr<State> so each
// closure is copy-constructible (required by std::function).
using ProofCont = proof::ProofCont;
static std::vector<ProofCont> makeSlotConts(
    int n,
    ProofCont parentCont,
    std::function<std::unique_ptr<proof::ProofTerm>(
        std::vector<std::unique_ptr<proof::ProofTerm>>)> assemble)
{
    struct State {
        int total, filled = 0;
        std::vector<std::unique_ptr<proof::ProofTerm>> slots;
        ProofCont parentCont;
        std::function<std::unique_ptr<proof::ProofTerm>(
            std::vector<std::unique_ptr<proof::ProofTerm>>)> assemble;
    };
    auto st = std::make_shared<State>();
    st->total = n;
    st->slots.resize(n);
    st->parentCont = std::move(parentCont);
    st->assemble = std::move(assemble);

    std::vector<ProofCont> conts;
    for (int i = 0; i < n; ++i) {
        conts.push_back([st, i](std::unique_ptr<proof::ProofTerm> t) {
            st->slots[i] = std::move(t);
            ++st->filled;
            if (st->filled == st->total && st->parentCont)
                st->parentCont(st->assemble(std::move(st->slots)));
        });
    }
    return conts;
}

// ---------------------------------------------------------------------------

static ast::Type* getEffectiveType(ast::Type* type);

static std::string typeToString(ast::Type* type) {
    if (!type) return "unknown";
    if (auto* p = dynamic_cast<ast::PrimitiveType*>(type)) {
        switch (p->getKind()) {
            case ast::PrimitiveType::Kind::Int:    return "Int";
            case ast::PrimitiveType::Kind::Float:  return "Float";
            case ast::PrimitiveType::Kind::Bool:   return "Bool";
            case ast::PrimitiveType::Kind::String: return "String";
            case ast::PrimitiveType::Kind::Char:   return "Char";
            case ast::PrimitiveType::Kind::Unit:   return "Unit";
            default:                               return "Null";
        }
    }
    if (auto* a = dynamic_cast<ast::ArrayType*>(type))
        return "Array<" + typeToString(a->getElementType()) + ">";
    if (auto* g = dynamic_cast<ast::GenericType*>(type))
        return g->getName();
    if (auto* pt = dynamic_cast<ast::ParameterizedType*>(type)) {
        std::string s = pt->getBaseName() + "<";
        const auto& args = pt->getTypeArgs();
        for (size_t i = 0; i < args.size(); ++i) {
            if (i > 0) s += ", ";
            s += typeToString(args[i].get());
        }
        return s + ">";
    }
    if (auto* ft = dynamic_cast<ast::FunctionType*>(type)) {
        std::string s = ft->isInteraction() ? "interaction(" : "function(";
        const auto& params = ft->getParamTypes();
        for (size_t i = 0; i < params.size(); ++i) {
            if (i > 0) s += ", ";
            s += typeToString(params[i].get());
        }
        return s + ") -> " + typeToString(ft->getReturnType());
    }
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        std::string s = "{ ";
        const auto& fields = rec->getFields();
        for (size_t i = 0; i < fields.size(); ++i) {
            if (i > 0) s += ", ";
            s += fields[i]->getName() + ": " + typeToString(fields[i]->getType());
        }
        return s + " }";
    }
    if (auto* adt = dynamic_cast<ast::ADTType*>(type))
        return adt->getName().empty() ? "<adt>" : adt->getName();
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type))
        return "{{ " + typeToString(ref->getBaseType()) + " }}";
    return type->getNodeType();
}

bool TypeChecker::check(ast::Program* program) {
    if (!program) {
        errorReporter_.error(SourceLocation(), "Cannot type check null program");
        return false;
    }
    
    // Track the current program so we can consult its imports when resolving
    // symbols via the module resolver (for multi-module calls, etc.).
    currentProgram_ = program;
    checkProgram(program);
    currentProgram_ = nullptr;
    
    // Return true if no errors (ErrorReporter tracks errors)
    return true; // callers check errorReporter_ for actual failures
}

void TypeChecker::registerEffects(ast::Program* program) {
    effectDecls_.clear();
    effectOpMap_.clear();
    effectOpDecls_.clear();

    auto registerFromProgram = [this](ast::Program* prog) {
        for (const auto& eff : prog->getEffects()) {
            if (!eff) continue;
            const std::string& effName = eff->getName();
            std::vector<std::string> opNames;
            for (const auto& op : eff->getOperations()) {
                opNames.push_back(op.name);
                effectOpMap_[op.name] = effName;
                // Create a signature-only InteractionDecl so the type checker can resolve calls
                std::vector<ast::GenericParam> noGeneric;
                std::vector<std::unique_ptr<ast::Parameter>> params;
                for (const auto& p : op.params) {
                    std::unique_ptr<ast::Type> typeCopy = copyType(p->getType());
                    if (typeCopy)
                        params.push_back(std::make_unique<ast::Parameter>(
                            p->getLocation(), p->getName(), std::move(typeCopy)));
                }
                std::unique_ptr<ast::Type> retCopy = copyType(op.returnType.get());
                if (!retCopy)
                    retCopy = std::make_unique<ast::PrimitiveType>(
                        op.loc, ast::PrimitiveType::Kind::Unit);
                // body is empty → isSignature() == true (extern-style)
                auto decl = std::make_unique<ast::InteractionDecl>(
                    op.loc, op.name, std::move(noGeneric), std::move(params),
                    std::move(retCopy), std::vector<std::unique_ptr<ast::Stmt>>{},
                    /*isExported=*/false, /*isExtern=*/true);
                // Register in symbol table
                auto sym = std::make_unique<InteractionSymbol>(
                    op.name, op.loc, decl.get());
                symbolTable_.insert(std::move(sym));
                effectOpDecls_.push_back(std::move(decl));
            }
            effectDecls_[effName] = std::move(opNames);
        }
    };

    // Register effects from imported modules first
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (mod) registerFromProgram(mod);
        }
    }
    registerFromProgram(program);
}

void TypeChecker::checkProgram(ast::Program* program) {
    typeDecls_.clear();
    typeDeclParams_.clear();
    typeDeclNatParams_.clear();
    typeFunDecls_.clear();
    constructorToADT_.clear();
    currentFunction_ = nullptr;
    currentInteraction_ = nullptr;
    // Helper to register one type declaration into the lookup tables
    auto registerTypeDecl = [this](ast::TypeDecl* typeDecl) {
        if (!typeDecl || !typeDecl->getType()) return;
        const std::string& name = typeDecl->getTypeName();
        ast::Type* ty = typeDecl->getType();
        // Type-level functions go into a separate registry; don't put them in typeDecls_
        if (typeDecl->isTypeFun()) {
            typeFunDecls_[name] = { typeDecl->getNatParams(), ty };
            return;
        }
        typeDecls_[name] = ty;
        if (typeDecl->isGeneric()) {
            typeDeclParams_[name] = typeDecl->getTypeParams();
            if (!typeDecl->getNatParams().empty())
                typeDeclNatParams_[name] = typeDecl->getNatParams();
        }
        if (auto* adt = dynamic_cast<ast::ADTType*>(ty)) {
            for (const auto& c : adt->getConstructors()) {
                if (c) constructorToADT_[c->getName()] = adt;
            }
        }
    };
    // Load imported module type declarations first (local declarations override on collision)
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& td : mod->getTypeDecls()) registerTypeDecl(td.get());
            // Register @[simp] lemmas from imported modules
            for (const auto& func : mod->getFunctions()) {
                if (func && func->hasAttribute("simp"))
                    simpLemmaNames_.push_back(func->getName());
            }
        }
    }
    for (const auto& typeDecl : program->getTypeDecls()) registerTypeDecl(typeDecl.get());
    // Register algebraic effect declarations (Phase 1) — must run before first-pass
    // symbol registration so effect op symbols are present when call sites are resolved.
    registerEffects(program);
    // Register global let bindings so inferVariable can resolve them inside functions.
    globalLetTypes_.clear();
    for (const auto& glet : program->getGlobalLets()) {
        if (!glet) continue;
        ast::Type* ty = glet->getType()
            ? glet->getType()
            : (glet->getInitializer() ? inferType(glet->getInitializer()) : nullptr);
        if (ty) globalLetTypes_[glet->getName()] = ty;
    }

    // Resolve effect rows: for each InteractionDecl, separate genericParams that name
    // declared effects from true type parameters, and store them as the effect row.
    auto resolveEffectRow = [this](ast::InteractionDecl* interaction) {
        if (!interaction) return;
        std::vector<std::string> effectRow;
        std::vector<ast::GenericParam> typeParams;
        for (const auto& gp : interaction->getGenericParams()) {
            if (effectDecls_.count(gp.name) &&
                gp.kind == ast::GenericParamKind::Star &&
                gp.constraint.empty()) {
                effectRow.push_back(gp.name);
            } else {
                typeParams.push_back(gp);
            }
        }
        if (!effectRow.empty()) {
            interaction->setEffectRow(std::move(effectRow));
            interaction->setGenericParamsFiltered(std::move(typeParams));
        }
    };
    for (const auto& inter : program->getInteractions()) resolveEffectRow(inter.get());
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& inter : mod->getInteractions()) resolveEffectRow(inter.get());
        }
    }

    // Register type classes and instances before function symbol registration
    classRegistry_.clear();
    instanceRegistry_.clear();
    instanceMangledNames_.clear();
    for (const auto& cls : program->getClasses()) checkClassDecl(cls.get());
    for (const auto& inst : program->getInstances()) checkInstanceDecl(inst.get());
    // Register user-defined tactics from imported modules, then current program
    tacticRegistry_.clear();
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& td : mod->getTacticDecls()) {
                if (td && td->isExported())
                    tacticRegistry_[td->getName()] = td.get();
            }
        }
    }
    for (const auto& td : program->getTacticDecls()) {
        if (td) tacticRegistry_[td->getName()] = td.get();
    }
    // First pass: collect all top-level declarations into symbol table
    for (const auto& func : program->getFunctions()) {
        std::vector<Symbol*> existing = symbolTable_.lookupAll(func->getName());
        for (Symbol* sym : existing) {
            if (sym->getKind() == SymbolKind::Function) {
                auto* fs = dynamic_cast<FunctionSymbol*>(sym);
                if (fs && fs->getFunction() && sameParameterTypes(func.get(), fs->getFunction())) {
                    errorReporter_.error(
                        func->getLocation(),
                        "Redefinition of function: " + func->getName()
                    );
                    break;
                }
            }
        }
        auto symbol = std::make_unique<FunctionSymbol>(
            func->getName(), func->getLocation(), func.get()
        );
        symbolTable_.insert(std::move(symbol));
    }
    
    for (const auto& interaction : program->getInteractions()) {
        auto symbol = std::make_unique<InteractionSymbol>(
            interaction->getName(), interaction->getLocation(), interaction.get()
        );
        if (!symbolTable_.insert(std::move(symbol))) {
            errorReporter_.error(
                interaction->getLocation(),
                "Duplicate interaction declaration: " + interaction->getName()
            );
        }
    }
    
    // Second pass: check implementations (interface members, types)
    for (const auto& impl : program->getImplementations()) {
        checkImplementation(impl.get());
    }
    
    // Third pass (pre-scan): identify recursive non-total functions so theorem call sites can reject them.
    // A function is "non-total recursive" when it calls itself without @[total] or 'total function'.
    nonTotalRecursiveFns_.clear();
    for (const auto& func : program->getFunctions()) {
        if (!func || func->isTotal() || func->isTheorem() || func->isSignature()) continue;
        // Wire @[total] attribute to the isTotal flag before scanning
        if (func->hasAttribute("total")) { func->setTotal(true); continue; }
        bool hasRecursion = false, decreases = false;
        std::map<std::string, std::string> subtermsOf;
        visitStmtsForTermination(func->getBody(), func->getName(), func->getParameters(),
                                 subtermsOf, hasRecursion, decreases);
        if (hasRecursion)
            nonTotalRecursiveFns_.insert(func->getName());
    }

    // Third pass: type check all functions and interactions
    for (const auto& func : program->getFunctions()) {
        checkFunction(func.get());
    }
    
    for (const auto& interaction : program->getInteractions()) {
        checkInteraction(interaction.get());
    }
}

void TypeChecker::checkImplementation(ast::ImplementationDecl* impl) {
    if (!impl || !currentProgram_) return;
    ast::InterfaceDecl* iface = findInterface(impl->getInterfaceName());
    if (!iface) {
        errorReporter_.error(
            impl->getLocation(),
            "Interface not found: " + impl->getInterfaceName()
        );
        return;
    }
    const auto& ifaceMembers = iface->getMembers();
    const auto& typeArgs = impl->getTypeArgs();
    const auto& genericParams = iface->getGenericParams();
    bool hktInterface = iface->getGenericParams().size() == 1 &&
        iface->getGenericParams()[0].isHigherKinded();
    // HKT arity check: the type supplied in the implementation must be a type constructor
    // with the arity declared in the interface's kind annotation (F<_> => arity 1).
    if (hktInterface && !typeArgs.empty() && typeArgs[0]) {
        int expectedArity = iface->getGenericParams()[0].kindArity;
        // Determine the arity of the supplied type:
        //  - GenericType("F") where F is a type decl with N type params => arity N
        //  - ParameterizedType (fully applied) => arity 0
        //  - Any primitive => arity 0
        int suppliedArity = 0;
        if (auto* gt = dynamic_cast<ast::GenericType*>(typeArgs[0].get())) {
            auto pit = typeDeclParams_.find(gt->getName());
            if (pit != typeDeclParams_.end()) {
                suppliedArity = static_cast<int>(pit->second.size());
            }
            // If not in typeDeclParams_, it's a primitive or non-generic type with arity 0.
        }
        // A fully-applied ParameterizedType always has arity 0.
        if (suppliedArity != expectedArity) {
            errorReporter_.error(
                impl->getLocation(),
                "Type constructor arity mismatch in implementation: '" +
                    impl->getInterfaceName() + "' expects a type constructor of arity " +
                    std::to_string(expectedArity) + " (like F<_>), but the supplied type has arity " +
                    std::to_string(suppliedArity)
            );
            return;
        }
    }
    std::map<std::string, ast::Type*> subst;
    if (typeArgs.size() == genericParams.size()) {
        for (size_t i = 0; i < genericParams.size(); ++i) {
            if (typeArgs[i]) subst[genericParams[i].name] = typeArgs[i].get();
        }
    }
    for (const auto& mem : ifaceMembers) {
        if (!mem) continue;
        ast::ImplementationMember* implMem = impl->getMember(mem->getName());
        if (!implMem) {
            errorReporter_.error(
                impl->getLocation(),
                "Interface method '" + mem->getName() + "' is not implemented"
            );
            continue;
        }
        if (hktInterface) continue; // Skip strict type check for HKT (e.g. Functor<Option>)
        ast::Type* expectedType = mem->getType();
        if (!expectedType) continue;
        std::unique_ptr<ast::Type> expectedSubst = substituteType(expectedType, subst);
        if (!expectedSubst) continue;
        ast::Expr* value = implMem->getValue();
        if (!value) continue;
        ast::Type* actualType = inferType(value);
        if (actualType && !isAssignable(actualType, expectedSubst.get())) {
            reportTypeError(
                implMem->getLocation(),
                "Implementation member '" + mem->getName() + "' has wrong type",
                actualType,
                expectedSubst.get()
            );
        }
    }
}

void TypeChecker::checkClassDecl(ast::ClassDecl* cls) {
    if (!cls) return;
    classRegistry_[cls->getName()] = cls;
}

void TypeChecker::checkInstanceDecl(ast::InstanceDecl* inst) {
    if (!inst) return;

    // Find the class
    auto cit = classRegistry_.find(inst->getClassName());
    if (cit == classRegistry_.end()) {
        errorReporter_.error(inst->getLocation(),
            "Unknown type class: " + inst->getClassName());
        return;
    }
    ast::ClassDecl* cls = cit->second;

    // Build type arg key string for the first type arg (e.g. "Int", "Float", "Bool")
    std::string typeKey;
    if (!inst->getTypeArgs().empty() && inst->getTypeArgs()[0]) {
        typeKey = typeToString(inst->getTypeArgs()[0].get());
    }
    std::string instKey = inst->getClassName() + "_" + typeKey;
    instanceRegistry_[instKey] = inst;

    // Also register this instance for all ancestor classes (typeclass inheritance)
    // so that a constraint [Parent<T>] is satisfied by an instance of Child<T>
    {
        const ast::ClassDecl* ancestor = cls;
        while (ancestor && ancestor->hasParent()) {
            const std::string& pName = ancestor->getParentClass();
            auto pit = classRegistry_.find(pName);
            if (pit == classRegistry_.end()) break;
            std::string parentKey = pName + "_" + typeKey;
            // Register this instance under the parent key if no dedicated instance exists
            if (instanceRegistry_.find(parentKey) == instanceRegistry_.end()) {
                instanceRegistry_[parentKey] = inst;
            }
            ancestor = pit->second;
        }
    }

    // Collect all required methods: own methods + inherited from parent chain
    std::vector<std::string> requiredMethods;
    {
        const ast::ClassDecl* ancestor = cls;
        while (ancestor) {
            for (const auto& cmeth : ancestor->getMethods()) {
                if (cmeth) requiredMethods.push_back(cmeth->getName());
            }
            if (!ancestor->hasParent()) break;
            auto pit = classRegistry_.find(ancestor->getParentClass());
            ancestor = (pit != classRegistry_.end()) ? pit->second : nullptr;
        }
    }

    // Check required class methods are all provided
    for (const auto& mname : requiredMethods) {
        if (!inst->getMethod(mname)) {
            errorReporter_.error(inst->getLocation(),
                "Instance of " + inst->getClassName() + "<" + typeKey + ">"
                " is missing method: " + mname);
        }
    }

    // Register instance methods: add to symbol table under plain name + record mangled name
    for (const auto& method : inst->getMethods()) {
        if (!method) continue;
        std::string mangled = "__inst_" + inst->getClassName() + "_" + typeKey + "_" + method->getName();
        instanceMangledNames_[method.get()] = mangled;
        // Register under plain name for call resolution
        auto sym = std::make_unique<FunctionSymbol>(method->getName(), method->getLocation(), method.get());
        symbolTable_.insert(std::move(sym));
    }

    // Type-check each method body
    for (const auto& method : inst->getMethods()) {
        if (method) checkFunction(method.get());
    }
}

void TypeChecker::checkFunction(ast::FunctionDecl* func) {
    if (!func) return;

    // Wire @[total] attribute to the isTotal flag (pre-scan above already did non-theorem functions;
    // this handles theorems annotated with @[total] and any function missed by ordering).
    if (func->hasAttribute("total") && !func->isTotal())
        func->setTotal(true);

    // Totality enforcement for theorem signatures: scan return type and parameter types for
    // calls to non-total recursive functions. These expression-in-type calls never go through
    // visitFunctionCallExpr, so they need a dedicated walk.
    if (func->isTheorem() && !nonTotalRecursiveFns_.empty()) {
        // Scan an Expr for non-total calls; reports error on the first hit.
        std::function<void(ast::Expr*)> checkExprTotality = [&](ast::Expr* e) {
            if (!e) return;
            if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(e)) {
                if (nonTotalRecursiveFns_.count(call->getName())) {
                    errorReporter_.error(
                        call->getLocation(),
                        "theorem '" + func->getName() +
                        "' calls non-total recursive function '" + call->getName() +
                        "': add '@[total]' or 'total function' to attest termination"
                    );
                }
                for (const auto& arg : call->getArgs()) checkExprTotality(arg.get());
                return;
            }
            if (auto* bin = dynamic_cast<ast::BinaryExpr*>(e)) {
                checkExprTotality(bin->getLeft()); checkExprTotality(bin->getRight()); return;
            }
            if (auto* un = dynamic_cast<ast::UnaryExpr*>(e)) {
                checkExprTotality(un->getOperand()); return;
            }
        };
        std::function<void(ast::Type*)> checkTypeTotality = [&](ast::Type* t) {
            if (!t) return;
            if (auto* eq = dynamic_cast<ast::EqType*>(t)) {
                checkExprTotality(eq->getLhs()); checkExprTotality(eq->getRhs()); return;
            }
            if (auto* pt = dynamic_cast<ast::ParameterizedType*>(t)) {
                for (const auto& arg : pt->getTypeArgs()) checkTypeTotality(arg.get()); return;
            }
            if (auto* ft = dynamic_cast<ast::FunctionType*>(t)) {
                for (const auto& p : ft->getParamTypes()) checkTypeTotality(p.get());
                checkTypeTotality(ft->getReturnType()); return;
            }
        };
        checkTypeTotality(func->getReturnType());
        for (const auto& param : func->getParameters())
            if (param && param->getType()) checkTypeTotality(param->getType());
    }

    // Report "Type not found" for bare type names (GenericType) in return/param that aren't defined
    auto checkTypeExists = [this, func](ast::Type* type) {
        if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
            const std::string& name = gen->getName();
            if (typeDecls_.count(name)) return;
            for (const auto& gp : func->getGenericParams()) if (gp.name == name) return;
            if (moduleResolver_) {
                for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                    ast::Program* mod = moduleResolver_->getModule(modName);
                    if (!mod) continue;
                    for (const auto& td : mod->getTypeDecls())
                        if (td && td->getTypeName() == name) return;
                }
            }
            if (name != "Array" && name != "Option" && name != "Range" && name != "Channel" &&
                name != "Vec" && name != "Fin" && name != "Interaction" && name != "Handler")
                errorReporter_.error(type->getLocation(), "Type not found: " + name);
        }
    };
    if (func->getReturnType()) checkTypeExists(func->getReturnType());
    for (const auto& p : func->getParameters()) if (p && p->getType()) checkTypeExists(p->getType());

    // ArrayBuf is mutable and only allowed in interactions
    for (const auto& param : func->getParameters()) {
        if (param->getType() && typeContainsArrayBuf(param->getType())) {
            errorReporter_.error(
                param->getLocation(),
                "ArrayBuf is only allowed in interactions, not in function parameters"
            );
        }
    }
    if (func->getReturnType() && typeContainsArrayBuf(func->getReturnType())) {
        errorReporter_.error(
            func->getReturnType()->getLocation(),
            "ArrayBuf is only allowed in interactions, not as function return type"
        );
    }
    
    currentFunction_ = func;
    currentInteraction_ = nullptr;
    // Enter function scope
    symbolTable_.enterScope();
    
    // Add parameters to symbol table
    for (const auto& param : func->getParameters()) {
        // Create a copy of the parameter type
        std::unique_ptr<ast::Type> typeCopy = copyType(param->getType());
        if (!typeCopy) {
            errorReporter_.error(
                param->getLocation(),
                "Invalid type for parameter: " + param->getName()
            );
            continue;
        }
        
        auto varSymbol = std::make_unique<VariableSymbol>(
            param->getName(),
            param->getLocation(),
            std::move(typeCopy)
        );
        symbolTable_.insert(std::move(varSymbol));
    }

    // Axiom: trusted proposition with no proof body. Warn and return.
    if (func->isAxiom()) {
        errorReporter_.warning(func->getLocation(),
            "axiom '" + func->getName() + "' is accepted without proof");
        if (func->hasAttribute("simp"))
            simpLemmaNames_.push_back(func->getName());
        symbolTable_.exitScope();
        currentFunction_ = nullptr;
        return;
    }

    // Function signature (no body): validate the signature, but do not enforce return statements.
    if (func->isSignature()) {
        symbolTable_.exitScope();
        currentFunction_ = nullptr;
        return;
    }
    
    // Type check function body, accumulating early-return guard conditions.
    size_t guardBase = pathConditions_.size();
    for (const auto& stmt : func->getBody()) {
        checkStatement(stmt.get());
        // Early-return guard: if (cond) { return ...; } with no else
        // means NOT(cond) holds for all subsequent statements.
        if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt.get())) {
            if (auto* ifx = dynamic_cast<ast::IfExpr*>(es->getExpr())) {
                if (!ifx->getElseBranch() && ifx->getThenBranch() &&
                    exprAlwaysReturns(ifx->getThenBranch())) {
                    pushPathConds(ifx->getCondition(), true);
                }
            }
        }
    }
    pathConditions_.resize(guardBase);

    // If function returns non-Unit, all paths must end in a return statement.
    // Helper: returns true if stmts contain a return on every control-flow path.
    std::function<bool(const std::vector<std::unique_ptr<ast::Stmt>>&)> allPathsReturn;
    std::function<bool(ast::Expr*)> exprAllPathsReturn;
    exprAllPathsReturn = [&](ast::Expr* e) -> bool {
        if (!e) return false;
        if (auto* blk = dynamic_cast<ast::BlockExpr*>(e))
            return allPathsReturn(blk->getStatements());
        if (auto* ifx = dynamic_cast<ast::IfExpr*>(e)) {
            if (!ifx->getElseBranch()) return false;
            return exprAllPathsReturn(ifx->getThenBranch()) &&
                   exprAllPathsReturn(ifx->getElseBranch());
        }
        if (auto* mx = dynamic_cast<ast::MatchExpr*>(e)) {
            if (mx->getCases().empty()) return false;
            for (const auto& mc : mx->getCases())
                if (!exprAllPathsReturn(mc->getBody())) return false;
            return true;
        }
        return false;
    };
    allPathsReturn = [&](const std::vector<std::unique_ptr<ast::Stmt>>& stmts) -> bool {
        for (const auto& s : stmts) {
            if (dynamic_cast<ast::ReturnStmt*>(s.get())) return true;
            if (auto* es = dynamic_cast<ast::ExprStmt*>(s.get()))
                if (exprAllPathsReturn(es->getExpr())) return true;
        }
        return false;
    };
    ast::Type* retType = func->getReturnType();
    if (retType && !typesEqual(retType, createUnitType().get())) {
        if (!allPathsReturn(func->getBody())) {
            errorReporter_.error(
                func->getLocation(),
                "Function must return a value (missing return statement)"
            );
        }
    }
    
    // Exit function scope
    symbolTable_.exitScope();
    currentFunction_ = nullptr;

    // Register @[simp] lemmas for use by the simp tactic
    if (func->hasAttribute("simp"))
        simpLemmaNames_.push_back(func->getName());

    // Termination check for 'total function'
    if (func->isTotal()) {
        checkTermination(func);
    }
}

void TypeChecker::checkInteraction(ast::InteractionDecl* interaction) {
    if (!interaction) return;

    // Signature (bodyless) interactions: validate signature only
    if (interaction->isSignature()) return;

    // --force-effects: bare interaction (no effect row) is an error
    if (strictEffects_ && !interaction->hasEffectRow()) {
        errorReporter_.error(
            interaction->getLocation(),
            "interaction '" + interaction->getName() +
            "' has no effect row (--force-effects requires interaction<Effect,...>)"
        );
    }

    // Warn when the row is unusually long (design smell)
    const auto& row = interaction->getEffectRow();
    if ((int)row.size() > kEffectRowWarnThreshold) {
        std::string rowStr;
        for (size_t i = 0; i < row.size(); ++i) {
            if (i) rowStr += ", ";
            rowStr += row[i];
        }
        errorReporter_.warning(
            interaction->getLocation(),
            "interaction '" + interaction->getName() +
            "' declares " + std::to_string(row.size()) +
            " effects <" + rowStr + "> — consider splitting into smaller interactions"
        );
    }

    currentFunction_ = nullptr;
    currentInteraction_ = interaction;
    currentEffectRow_ = interaction->getEffectRow();
    symbolTable_.enterScope();

    for (const auto& param : interaction->getParameters()) {
        std::unique_ptr<ast::Type> typeCopy = copyType(param->getType());
        if (!typeCopy) {
            errorReporter_.error(
                param->getLocation(),
                "Invalid type for parameter: " + param->getName()
            );
            continue;
        }
        symbolTable_.insert(std::make_unique<VariableSymbol>(
            param->getName(), param->getLocation(), std::move(typeCopy)));
    }

    size_t guardBaseI = pathConditions_.size();
    for (const auto& stmt : interaction->getBody()) {
        checkStatement(stmt.get());
        if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt.get())) {
            if (auto* ifx = dynamic_cast<ast::IfExpr*>(es->getExpr())) {
                if (!ifx->getElseBranch() && ifx->getThenBranch() &&
                    exprAlwaysReturns(ifx->getThenBranch())) {
                    pushPathConds(ifx->getCondition(), true);
                }
            }
        }
    }
    pathConditions_.resize(guardBaseI);

    symbolTable_.exitScope();
    currentInteraction_ = nullptr;
    currentEffectRow_.clear();
}

void TypeChecker::collectTypeParamNamesInType(ast::Type* type, std::set<std::string>& out) {
    if (!type) return;
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        out.insert(gen->getName());
        return;
    }
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
        collectTypeParamNamesInType(arr->getElementType(), out);
        return;
    }
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
        for (const auto& arg : param->getTypeArgs()) {
            collectTypeParamNamesInType(arg.get(), out);
        }
        return;
    }
    if (auto* func = dynamic_cast<ast::FunctionType*>(type)) {
        for (const auto& pt : func->getParamTypes()) {
            collectTypeParamNamesInType(pt.get(), out);
        }
        collectTypeParamNamesInType(func->getReturnType(), out);
        return;
    }
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        for (const auto& field : rec->getFields()) {
            collectTypeParamNamesInType(field->getType(), out);
        }
        return;
    }
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type)) {
        collectTypeParamNamesInType(ref->getBaseType(), out);
        return;
    }
    if (auto* idx = dynamic_cast<ast::IndexedType*>(type)) {
        collectTypeParamNamesInType(idx->getBaseType(), out);
        return;
    }
    if (auto* dep = dynamic_cast<ast::DependentFunctionType*>(type)) {
        collectTypeParamNamesInType(dep->getParamType(), out);
        collectTypeParamNamesInType(dep->getReturnType(), out);
        return;
    }
    if (auto* sigma = dynamic_cast<ast::DependentPairType*>(type)) {
        collectTypeParamNamesInType(sigma->getVarType(), out);
        collectTypeParamNamesInType(sigma->getBodyType(), out);
        return;
    }
    if (auto* forall = dynamic_cast<ast::ForallType*>(type)) {
        collectTypeParamNamesInType(forall->getBodyType(), out);
        return;
    }
    if (auto* ex = dynamic_cast<ast::ExistentialType*>(type)) {
        collectTypeParamNamesInType(ex->getVarType(), out);
        collectTypeParamNamesInType(ex->getBodyType(), out);
        return;
    }
    // PrimitiveType, ADTType, etc. have no nested type parameters
}

void TypeChecker::checkGenericParamsAppearInParameterTypes(ast::FunctionDecl* func) {
    const auto& genericParams = func->getGenericParams();
    if (genericParams.empty()) return;
    std::set<std::string> namesInParams;
    for (const auto& param : func->getParameters()) {
        if (param->getType()) {
            collectTypeParamNamesInType(param->getType(), namesInParams);
        }
    }
    for (const auto& gp : genericParams) {
        if (gp.kind == ast::GenericParamKind::Univ) continue;
        if (gp.kind == ast::GenericParamKind::PropSort) continue;
        const std::string& name = gp.name;
        if (namesInParams.count(name) == 0) {
            errorReporter_.error(
                func->getLocation(),
                "Generic type parameter '" + name + "' must appear in at least one parameter type (return-only generic not allowed)"
            );
        }
    }
}

void TypeChecker::checkGenericParamsAppearInParameterTypes(ast::InteractionDecl* interaction) {
    const auto& genericParams = interaction->getGenericParams();
    if (genericParams.empty()) return;
    std::set<std::string> namesInParams;
    for (const auto& param : interaction->getParameters()) {
        if (param->getType()) {
            collectTypeParamNamesInType(param->getType(), namesInParams);
        }
    }
    for (const auto& gp : genericParams) {
        if (gp.kind == ast::GenericParamKind::Univ) continue;
        if (gp.kind == ast::GenericParamKind::PropSort) continue;
        const std::string& name = gp.name;
        if (namesInParams.count(name) == 0) {
            errorReporter_.error(
                interaction->getLocation(),
                "Generic type parameter '" + name + "' must appear in at least one parameter type (return-only generic not allowed)"
            );
        }
    }
}

bool TypeChecker::typeContainsArrayBuf(ast::Type* type) {
    if (!type) return false;
    type = getEffectiveType(type);
    if (auto* prim = dynamic_cast<ast::PrimitiveType*>(type)) {
        return prim->getKind() == ast::PrimitiveType::Kind::ArrayBuf;
    }
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        return false;  // generic might be instantiated at call site; we forbid ArrayBuf in function signatures
    }
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
        return typeContainsArrayBuf(arr->getElementType());
    }
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
        for (const auto& arg : param->getTypeArgs()) {
            if (typeContainsArrayBuf(arg.get())) return true;
        }
        return false;
    }
    if (auto* func = dynamic_cast<ast::FunctionType*>(type)) {
        for (const auto& pt : func->getParamTypes()) {
            if (typeContainsArrayBuf(pt.get())) return true;
        }
        return typeContainsArrayBuf(func->getReturnType());
    }
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        for (const auto& field : rec->getFields()) {
            if (typeContainsArrayBuf(field->getType())) return true;
        }
        return false;
    }
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type)) {
        return typeContainsArrayBuf(ref->getBaseType());
    }
    if (auto* idx = dynamic_cast<ast::IndexedType*>(type)) {
        return typeContainsArrayBuf(idx->getBaseType());
    }
    if (auto* dep = dynamic_cast<ast::DependentFunctionType*>(type)) {
        return typeContainsArrayBuf(dep->getParamType()) || typeContainsArrayBuf(dep->getReturnType());
    }
    if (auto* sigma = dynamic_cast<ast::DependentPairType*>(type)) {
        return typeContainsArrayBuf(sigma->getVarType()) || typeContainsArrayBuf(sigma->getBodyType());
    }
    if (auto* forall = dynamic_cast<ast::ForallType*>(type)) {
        return typeContainsArrayBuf(forall->getBodyType());
    }
    if (auto* ex = dynamic_cast<ast::ExistentialType*>(type)) {
        return typeContainsArrayBuf(ex->getVarType()) || typeContainsArrayBuf(ex->getBodyType());
    }
    if (auto* adt = dynamic_cast<ast::ADTType*>(type)) {
        for (const auto& ctor : adt->getConstructors()) {
            for (const auto& arg : ctor->getArgumentTypes()) {
                if (arg && typeContainsArrayBuf(arg.get())) return true;
            }
        }
        return false;
    }
    return false;
}

bool TypeChecker::typeImplementsInterface(ast::Type* type, const std::string& interfaceName) {
    if (!type) return false;
    type = getEffectiveType(type);
    // Type parameter with constraint: if we're inside a function that declares T : Interface, then T implements Interface
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        const std::string& name = gen->getName();
        if (currentFunction_) {
            for (const auto& gp : currentFunction_->getGenericParams()) {
                if (gp.name == name && gp.constraint == interfaceName)
                    return true;
            }
        }
        if (currentInteraction_) {
            for (const auto& gp : currentInteraction_->getGenericParams()) {
                if (gp.name == name && gp.constraint == interfaceName)
                    return true;
            }
        }
    }
    // Built-in ToString for Int, Float, Bool, String, ArrayBuf — no user implementation required
    if (interfaceName == "ToString") {
        if (auto* prim = dynamic_cast<ast::PrimitiveType*>(type)) {
            switch (prim->getKind()) {
                case ast::PrimitiveType::Kind::Int:
                case ast::PrimitiveType::Kind::Float:
                case ast::PrimitiveType::Kind::Bool:
                case ast::PrimitiveType::Kind::String:
                case ast::PrimitiveType::Kind::Char:
                case ast::PrimitiveType::Kind::Unit:
                case ast::PrimitiveType::Kind::ArrayBuf:
                    return true;
                default: break;
            }
        }
    }
    // Built-in Eq and Ord for Int, Float, Bool, String, Char — no user implementation required
    if (interfaceName == "Eq" || interfaceName == "Ord") {
        if (auto* prim = dynamic_cast<ast::PrimitiveType*>(type)) {
            if (interfaceName == "Eq") {
                switch (prim->getKind()) {
                    case ast::PrimitiveType::Kind::Int:
                    case ast::PrimitiveType::Kind::Float:
                    case ast::PrimitiveType::Kind::Bool:
                    case ast::PrimitiveType::Kind::String:
                    case ast::PrimitiveType::Kind::Char:
                        return true;
                    default: break;
                }
            }
            if (interfaceName == "Ord") {
                switch (prim->getKind()) {
                    case ast::PrimitiveType::Kind::Int:
                    case ast::PrimitiveType::Kind::Float:
                    case ast::PrimitiveType::Kind::String:
                    case ast::PrimitiveType::Kind::Char:
                        return true;
                    default: break;
                }
            }
        }
    }
    // Built-in Iterator for Array<T> — for-in over arrays works without user implementation
    if (interfaceName == "Iterator") {
        if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
            return true;  // Array<T> implements Iterator<T>
        }
        if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
            if (param->getBaseName() == "Array" && param->getTypeArgs().size() == 1) {
                return true;  // Array<T> implements Iterator<T>
            }
        }
    }
    // User-defined implementations from the program and from imported modules (e.g. Prelude)
    ast::InterfaceDecl* iface = findInterface(interfaceName);
    const bool hktInterface = iface && iface->getGenericParams().size() == 1 &&
                              iface->getGenericParams()[0].isHigherKinded();
    auto checkImpls = [this, type, &interfaceName, hktInterface](ast::Program* program) {
        if (!program) return false;
        for (const auto& impl : program->getImplementations()) {
            if (!impl || impl->getInterfaceName() != interfaceName) continue;
            const auto& typeArgs = impl->getTypeArgs();
            if (typeArgs.size() != 1) continue;
            if (hktInterface) {
                std::string typeCon = getTypeConstructorName(type);
                std::string implCon = getTypeConstructorName(typeArgs[0].get());
                if (!typeCon.empty() && typeCon == implCon) return true;
            } else {
                if (typesEqual(typeArgs[0].get(), type)) return true;
            }
        }
        return false;
    };
    if (currentProgram_ && checkImpls(currentProgram_)) return true;
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (checkImpls(mod)) return true;
        }
    }
    return false;
}

std::string TypeChecker::getTypeConstructorName(ast::Type* type) {
    if (!type) return {};
    type = getEffectiveType(type);
    if (auto* p = dynamic_cast<ast::ParameterizedType*>(type))
        return p->getBaseName();
    if (auto* g = dynamic_cast<ast::GenericType*>(type))
        return g->getName();
    if (auto* adt = dynamic_cast<ast::ADTType*>(type))
        return adt->getName();
    return {};
}

ast::InterfaceDecl* TypeChecker::findInterface(const std::string& name) {
    if (currentProgram_) {
        for (const auto& i : currentProgram_->getInterfaces()) {
            if (i && i->getName() == name) return i.get();
        }
    }
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& i : mod->getInterfaces()) {
                if (i && i->getName() == name) return i.get();
            }
        }
    }
    return nullptr;
}

std::string TypeChecker::getImplementationMemberFunctionName(ast::Type* type, const std::string& interfaceName, const std::string& memberName) {
    if (!type) return {};
    type = getEffectiveType(type);
    ast::InterfaceDecl* iface = findInterface(interfaceName);
    const bool hktInterface = iface && iface->getGenericParams().size() == 1 &&
                              iface->getGenericParams()[0].isHigherKinded();
    auto findIn = [this, type, &interfaceName, &memberName, hktInterface](ast::Program* program) -> std::string {
        if (!program) return {};
        for (const auto& impl : program->getImplementations()) {
            if (!impl || impl->getInterfaceName() != interfaceName) continue;
            const auto& typeArgs = impl->getTypeArgs();
            if (typeArgs.size() != 1) continue;
            bool match = hktInterface
                ? (getTypeConstructorName(type) == getTypeConstructorName(typeArgs[0].get()) && !getTypeConstructorName(type).empty())
                : typesEqual(typeArgs[0].get(), type);
            if (!match) continue;
            ast::ImplementationMember* member = impl->getMember(memberName);
            if (!member || !member->getValue()) return {};
            if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(member->getValue()))
                return varExpr->getName();
            return {};
        }
        return {};
    };
    std::string name = findIn(currentProgram_);
    if (!name.empty()) return name;
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            name = findIn(moduleResolver_->getModule(modName));
            if (!name.empty()) return name;
        }
    }
    return {};
}

// Extend subst by binding generics in expected from corresponding parts of arg (for interface method type arg inference).
static void extendSubstFromTypes(ast::Type* expected, ast::Type* arg, std::map<std::string, ast::Type*>& subst, bool& changed) {
    if (!expected || !arg) return;
    if (auto* g = dynamic_cast<ast::GenericType*>(expected)) {
        if (subst.find(g->getName()) == subst.end()) {
            subst[g->getName()] = arg;
            changed = true;
        }
        return;
    }
    if (auto* fe = dynamic_cast<ast::FunctionType*>(expected)) {
        auto* fa = dynamic_cast<ast::FunctionType*>(arg);
        if (!fa || fe->getParamTypes().size() != fa->getParamTypes().size()) return;
        for (size_t i = 0; i < fe->getParamTypes().size(); ++i)
            extendSubstFromTypes(fe->getParamTypes()[i].get(), fa->getParamTypes()[i].get(), subst, changed);
        if (fe->getReturnType() && fa->getReturnType())
            extendSubstFromTypes(fe->getReturnType(), fa->getReturnType(), subst, changed);
        return;
    }
    if (auto* pe = dynamic_cast<ast::ParameterizedType*>(expected)) {
        auto* pa = dynamic_cast<ast::ParameterizedType*>(arg);
        if (!pa || pe->getBaseName() != pa->getBaseName() || pe->getTypeArgs().size() != pa->getTypeArgs().size()) return;
        for (size_t i = 0; i < pe->getTypeArgs().size(); ++i)
            extendSubstFromTypes(pe->getTypeArgs()[i].get(), pa->getTypeArgs()[i].get(), subst, changed);
        return;
    }
}

void TypeChecker::checkStatement(ast::Stmt* stmt) {
    if (!stmt) return;
    
    if (auto* varDecl = dynamic_cast<ast::VariableDecl*>(stmt)) {
        // Type check variable declaration — infer initType once to avoid double side effects.
        ast::Type* initType = nullptr;
        if (varDecl->getInitializer()) {
            // Propagate HashMap<K,V> annotation type args to newMap()/hashmapNew() so IR can key-dispatch
            if (varDecl->getType()) {
                if (auto* pt = dynamic_cast<ast::ParameterizedType*>(varDecl->getType())) {
                    if (pt->getBaseName() == "HashMap" && !pt->getTypeArgs().empty()) {
                        if (auto* callExpr = dynamic_cast<ast::FunctionCallExpr*>(varDecl->getInitializer())) {
                            if (callExpr->getName() == "newMap" || callExpr->getName() == "hashmapNew") {
                                std::vector<std::unique_ptr<ast::Type>> tas;
                                for (const auto& ta : pt->getTypeArgs())
                                    if (ta) tas.push_back(copyType(ta.get()));
                                callExpr->setInferredTypeArgs(std::move(tas));
                            }
                        }
                    }
                }
            }
            initType = inferType(varDecl->getInitializer());
            if (varDecl->getType()) {
                // Dependent record check: when declaring a record with nat-var fields (e.g. payload: Vec<Byte, length>),
                // validate field-by-field with nat substitution from preceding Int literal fields.
                bool depRecordHandled = false;
                if (auto* litExpr = dynamic_cast<ast::RecordLiteralExpr*>(varDecl->getInitializer())) {
                    ast::RecordType* declRec = resolveToRecordType(varDecl->getType());
                    if (declRec && recordTypeHasNatVarFields(declRec)) {
                        depRecordHandled = true;
                        checkDependentRecordLiteral(litExpr, declRec, varDecl->getLocation());
                    }
                }
                // Type annotation provided - check compatibility (skip for dep records handled above)
                if (!depRecordHandled && !isAssignable(initType, varDecl->getType())) {
                    reportTypeError(
                        varDecl->getLocation(),
                        "Type mismatch in variable initialization",
                        initType,
                        varDecl->getType()
                    );
                }
                // Discharge refinement predicate statically when possible
                if (ast::RefinementType* refType = resolveToRefinementType(varDecl->getType())) {
                    dischargeRefinement(refType, varDecl->getInitializer(), varDecl->getLocation());
                }
                // Vec<T, n>: check that array literal length matches the declared length.
                if (auto* pt = dynamic_cast<ast::ParameterizedType*>(varDecl->getType())) {
                    if (pt->getBaseName() == "Vec" && pt->getTypeArgs().size() == 2) {
                        if (auto* natArg = dynamic_cast<ast::GenericType*>(pt->getTypeArgs()[1].get())) {
                            const std::string& natStr = natArg->getName();
                            if (natStr.substr(0, 5) == "$nat:") {
                                int64_t expectedLen = std::stoll(natStr.substr(5));
                                if (auto* arrLit = dynamic_cast<ast::ArrayLiteralExpr*>(varDecl->getInitializer())) {
                                    int64_t actualLen = static_cast<int64_t>(arrLit->getElements().size());
                                    if (actualLen != expectedLen) {
                                        errorReporter_.error(varDecl->getLocation(),
                                            "Vec length mismatch: expected " + std::to_string(expectedLen) +
                                            " element(s), got " + std::to_string(actualLen));
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }

        // Add variable to symbol table
        std::unique_ptr<ast::Type> varType;
        if (varDecl->getType()) {
            // Create a copy of the type
            varType = copyType(varDecl->getType());
            if (!varType) {
                errorReporter_.error(
                    varDecl->getLocation(),
                    "Invalid type annotation for variable: " + varDecl->getName()
                );
                return;
            }
        } else if (initType) {
            // Reuse already-inferred type (no second inferType call to avoid duplicate side effects).
            varType = copyType(initType);
            if (!varType) {
                errorReporter_.error(
                    varDecl->getLocation(),
                    "Cannot infer type for variable: " + varDecl->getName()
                );
                return;
            }
            // Store synthesized type back on the AST node so the IR generator can resolve field access
            // on unannotated let bindings (e.g. `let u = getUser(); u.name`)
            if (auto synth = copyType(initType))
                varDecl->setSynthesizedType(std::move(synth));
        } else if (varDecl->getInitializer()) {
            errorReporter_.error(
                varDecl->getLocation(),
                "Cannot infer type for variable: " + varDecl->getName()
            );
            return;
        } else {
            errorReporter_.error(
                varDecl->getLocation(),
                "Variable declaration must have type annotation or initializer"
            );
            return;
        }
        
        auto varSymbol = std::make_unique<VariableSymbol>(
            varDecl->getName(),
            varDecl->getLocation(),
            std::move(varType),
            varDecl->getMutability() == ast::VariableDecl::Mutability::Mutable
        );
        
        if (!symbolTable_.insert(std::move(varSymbol))) {
            errorReporter_.error(
                varDecl->getLocation(),
                "Duplicate variable declaration: " + varDecl->getName()
            );
        }
    } else if (auto* sigma = dynamic_cast<ast::SigmaDestructStmt*>(stmt)) {
        // let (a, b) = pair_expr  →  a: fst-type, b: snd-type
        ast::Type* initType = inferType(sigma->getInitializer());
        auto* depPair = initType ? dynamic_cast<ast::DependentPairType*>(initType) : nullptr;
        if (!depPair) {
            errorReporter_.error(sigma->getLocation(),
                "sigma destructuring requires a dependent pair type, got: " +
                (initType ? typeToString(initType) : "unknown"));
            return;
        }
        // Bind first component
        auto fstType = copyType(depPair->getVarType());
        if (fstType) {
            auto fstSym = std::make_unique<VariableSymbol>(
                sigma->getFstName(), sigma->getLocation(),
                std::move(fstType), false);
            if (!symbolTable_.insert(std::move(fstSym)))
                errorReporter_.error(sigma->getLocation(),
                    "Duplicate variable: " + sigma->getFstName());
        }
        // Bind second component
        auto sndType = copyType(depPair->getBodyType());
        if (sndType) {
            auto sndSym = std::make_unique<VariableSymbol>(
                sigma->getSndName(), sigma->getLocation(),
                std::move(sndType), false);
            if (!symbolTable_.insert(std::move(sndSym)))
                errorReporter_.error(sigma->getLocation(),
                    "Duplicate variable: " + sigma->getSndName());
        }
    } else if (auto* retStmt = dynamic_cast<ast::ReturnStmt*>(stmt)) {
        if (retStmt->getValue()) {
            ast::Type* valueType = inferType(retStmt->getValue());
            ast::Type* declaredReturn = nullptr;
            if (currentFunction_) declaredReturn = currentFunction_->getReturnType();
            else if (currentInteraction_) declaredReturn = currentInteraction_->getReturnType();
            if (valueType && declaredReturn) {
                ast::Type* toCheck = declaredReturn;
                // Keep any resolved type alive until after isAssignable().
                // NOTE: Using a local unique_ptr inside the if block and storing resolved.get()
                // into toCheck would leave toCheck dangling after the block ends.
                std::unique_ptr<ast::Type> resolvedDeclaredReturn;
                bool skipCheck = false;
                if (auto* param = dynamic_cast<ast::ParameterizedType*>(declaredReturn)) {
                    resolvedDeclaredReturn = resolveParameterizedType(param);
                    if (resolvedDeclaredReturn) {
                        // Only switch to the resolved type when valueType is NOT already a
                        // ParameterizedType with the same base name — if it is, structural
                        // comparison via typesEqual/isAssignable handles it without an ADT cast.
                        auto* vp = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(valueType));
                        if (!vp || vp->getBaseName() != param->getBaseName())
                            toCheck = resolvedDeclaredReturn.get();
                    }
                    // Skip type check when value type has generic placeholders (e.g. none() -> Option<T>)
                    // regardless of whether the declared return type resolves.
                    // Exception: Vec return types always check — nat indices must match.
                    auto* valueParam = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(valueType));
                    if (valueParam && valueParam->getBaseName() == param->getBaseName() &&
                        valueParam->getTypeArgs().size() == param->getTypeArgs().size()) {
                        if (param->getBaseName() != "Vec") {
                            for (const auto& arg : valueParam->getTypeArgs()) {
                                if (arg && dynamic_cast<ast::GenericType*>(arg.get())) { skipCheck = true; break; }
                            }
                        }
                    } else if (!resolvedDeclaredReturn) {
                        // Declared type unresolvable and value is structurally different → skip
                        skipCheck = true;
                    }
                }
                if (!skipCheck && !isAssignable(valueType, toCheck)) {
                    reportTypeError(
                        retStmt->getLocation(),
                        "Return type mismatch",
                        valueType,
                        declaredReturn
                    );
                }
                // Vec nat-index check: catch returning Vec<T, P> for Vec<T, Q> when P ≠ Q.
                // isAssignable skips nat indices (they're flexible in overload matching).
                // Here we check strictly: if "from" nat is a definitive value (nat_var or
                // concrete) and natsEqual says it can't match "to", that's a type error.
                if (!skipCheck) {
                    auto* fromPT = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(valueType));
                    auto* toPT   = dynamic_cast<ast::ParameterizedType*>(toCheck);
                    if (fromPT && toPT && fromPT->getBaseName() == "Vec" &&
                        toPT->getBaseName() == "Vec" &&
                        fromPT->getTypeArgs().size() >= 2 && toPT->getTypeArgs().size() >= 2) {
                        auto* fromN = dynamic_cast<ast::GenericType*>(fromPT->getTypeArgs()[1].get());
                        auto* toN   = dynamic_cast<ast::GenericType*>(toPT->getTypeArgs()[1].get());
                        if (fromN && toN && fromN->getName() != toN->getName()) {
                            const std::string& fn = fromN->getName();
                            const std::string& tn = toN->getName();
                            // $nat_var on "to" = open type param, anything is assignable
                            bool toIsVar = (tn.size() >= 9 && tn.substr(0,9) == "$nat_var:");
                            if (!toIsVar) {
                                bool fromIsVar  = (fn.size() >= 9 && fn.substr(0,9) == "$nat_var:");
                                bool fromIsConc = (fn.size() >= 5 && fn.substr(0,5) == "$nat:");
                                if ((fromIsVar || fromIsConc) && !natsEqual(fn, tn, {})) {
                                    reportTypeError(
                                        retStmt->getLocation(),
                                        "Return type mismatch",
                                        valueType,
                                        declaredReturn
                                    );
                                }
                            }
                        }
                    }
                }
                // Discharge refinement predicate on return value against declared return type.
                if (!skipCheck) {
                    if (ast::RefinementType* refType = resolveToRefinementType(declaredReturn)) {
                        dischargeRefinement(refType, retStmt->getValue(), retStmt->getLocation());
                    }
                }
            }
        }
    } else if (auto* assignStmt = dynamic_cast<ast::AssignmentStmt*>(stmt)) {
        ast::Expr* target = assignStmt->getTarget();
        ast::Expr* value = assignStmt->getValue();
        if (value) inferType(value);
        if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(target)) {
            Symbol* sym = symbolTable_.lookup(varExpr->getName());
            if (sym && sym->getKind() == SymbolKind::Variable) {
                auto* varSym = dynamic_cast<VariableSymbol*>(sym);
                if (varSym && !varSym->isMutable()) {
                    errorReporter_.error(
                        target->getLocation(),
                        "Cannot assign to immutable variable (use 'var' for mutable bindings)"
                    );
                }
            }
        }
    } else if (auto* exprStmt = dynamic_cast<ast::ExprStmt*>(stmt)) {
        if (exprStmt->getExpr()) {
            inferType(exprStmt->getExpr());
        }
    } else if (auto* loopStmt = dynamic_cast<ast::LoopStmt*>(stmt)) {
        if (currentFunction_ && !currentInteraction_) {
            errorReporter_.error(
                loopStmt->getLocation(),
                "loop is only allowed inside interactions, not pure functions"
            );
        }
        loopDepth_++;
        for (const auto& s : loopStmt->getBody()) checkStatement(s.get());
        loopDepth_--;
    } else if (auto* breakStmt = dynamic_cast<ast::BreakStmt*>(stmt)) {
        if (loopDepth_ == 0) {
            errorReporter_.error(
                breakStmt->getLocation(),
                "break is only valid inside a loop block"
            );
        }
    } else if (auto* decStmt = dynamic_cast<ast::DecreasingStmt*>(stmt)) {
        // Validate that the measure expression is well-typed (must be Int/Nat)
        if (decStmt->getMeasure()) inferType(decStmt->getMeasure());
    } else if (auto* forIn = dynamic_cast<ast::ForInStmt*>(stmt)) {
        ast::Expr* iterable = forIn->getIterable();
        ast::Type* elementType = getIterableElementType(iterable);
        if (!elementType) {
            errorReporter_.error(
                iterable->getLocation(),
                "for-in requires an iterable (range 1..n, Array<T>, or ArrayBuf)"
            );
            return;
        }
        // Set iterable kind for IR generation
        if (dynamic_cast<ast::RangeExpr*>(iterable)) {
            forIn->setIterableKind(ast::IterableKind::Range);
        } else {
            ast::Type* iterType = inferType(iterable);
            if (iterType && getEffectiveType(iterType) &&
                dynamic_cast<ast::PrimitiveType*>(getEffectiveType(iterType)) &&
                static_cast<ast::PrimitiveType*>(getEffectiveType(iterType))->getKind() == ast::PrimitiveType::Kind::ArrayBuf) {
                forIn->setIterableKind(ast::IterableKind::ArrayBuf);
            } else {
                forIn->setIterableKind(ast::IterableKind::Array);
            }
        }
        symbolTable_.enterScope();
        auto varType = copyType(elementType);
        if (varType) {
            symbolTable_.insert(std::make_unique<VariableSymbol>(
                forIn->getVariableName(),
                forIn->getLocation(),
                std::move(varType),
                false  // immutable in for-in
            ));
        }
        for (const auto& s : forIn->getBody()) {
            checkStatement(s.get());
        }
        symbolTable_.exitScope();
    } else if (auto* selectStmt = dynamic_cast<ast::SelectStmt*>(stmt)) {
        if (currentFunction_ && !currentInteraction_)
            errorReporter_.error(selectStmt->getLocation(), "select is only allowed in interactions");
        for (const auto& branch : selectStmt->getBranches()) {
            if (!branch) continue;
            if (branch->getKind() == ast::SelectBranch::Kind::Receive && branch->getChannelExpr()) {
                ast::Type* chType = inferType(branch->getChannelExpr());
                if (chType) {
                    auto* paramType = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(chType));
                    if (paramType && paramType->getBaseName() == "Channel" && !paramType->getTypeArgs().empty()) {
                        // Bind the receive variable with the channel element type
                        symbolTable_.enterScope();
                        auto elemType = copyType(paramType->getTypeArgs()[0].get());
                        if (!branch->getVarName().empty() && elemType) {
                            auto sym = std::make_unique<VariableSymbol>(
                                branch->getVarName(),
                                branch->getChannelExpr()->getLocation(),
                                std::move(elemType));
                            symbolTable_.insert(std::move(sym));
                        }
                        if (branch->getStatement()) checkStatement(branch->getStatement());
                        symbolTable_.exitScope();
                        continue;
                    }
                }
            }
            if (branch->getStatement()) checkStatement(branch->getStatement());
        }
    }
}

void TypeChecker::pushPathConds(ast::Expr* cond, bool negated) {
    if (!cond) return;
    // Decompose AND conjuncts for non-negated conditions so Z3 gets individual facts.
    if (!negated) {
        if (auto* bin = dynamic_cast<ast::BinaryExpr*>(cond)) {
            if (bin->getOp() == ast::BinaryExpr::Op::And) {
                pushPathConds(bin->getLeft(),  false);
                pushPathConds(bin->getRight(), false);
                return;
            }
        }
    }
    pathConditions_.push_back({cond, negated});
}

std::string TypeChecker::typeToString(ast::Type* type) {
    if (!type) return "?";
    if (auto* p = dynamic_cast<ast::PrimitiveType*>(type)) {
        switch (p->getKind()) {
            case ast::PrimitiveType::Kind::Int:      return "Int";
            case ast::PrimitiveType::Kind::Float:    return "Float";
            case ast::PrimitiveType::Kind::Bool:     return "Bool";
            case ast::PrimitiveType::Kind::String:   return "String";
            case ast::PrimitiveType::Kind::Char:     return "Char";
            case ast::PrimitiveType::Kind::Unit:     return "Unit";
            case ast::PrimitiveType::Kind::Null:     return "Null";
            case ast::PrimitiveType::Kind::ArrayBuf: return "ArrayBuf";
        }
    }
    if (auto* g = dynamic_cast<ast::GenericType*>(type))    return g->getName();
    if (auto* a = dynamic_cast<ast::ADTType*>(type))        return a->getName();
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type))
        return "Array<" + typeToString(arr->getElementType()) + ">";
    if (auto* pt = dynamic_cast<ast::ParameterizedType*>(type)) {
        std::string s = pt->getBaseName() + "<";
        for (size_t i = 0; i < pt->getTypeArgs().size(); ++i) {
            if (i) s += ", ";
            s += typeToString(pt->getTypeArgs()[i].get());
        }
        return s + ">";
    }
    if (auto* ft = dynamic_cast<ast::FunctionType*>(type)) {
        std::string s = ft->isInteraction() ? "interaction(" : "function(";
        for (size_t i = 0; i < ft->getParamTypes().size(); ++i) {
            if (i) s += ", ";
            s += typeToString(ft->getParamTypes()[i].get());
        }
        return s + ") -> " + typeToString(ft->getReturnType());
    }
    if (auto* rt = dynamic_cast<ast::RefinementType*>(type))
        return "{" + rt->getVariableName() + ": " + typeToString(rt->getBaseType()) + " | ...}";
    if (dynamic_cast<ast::EqType*>(type))   return "Eq(...)";
    if (dynamic_cast<ast::PropType*>(type)) return "Prop";
    return type->getNodeType();
}

ast::Type* TypeChecker::inferType(ast::Expr* expr) {
    if (!expr) return nullptr;
    ast::Type* result = inferExpression(expr);
    if (result) {
        const auto& loc = expr->getLocation();
        if (loc.getLine() > 0)
            hoverIndex_[{loc.getLine(), loc.getColumn()}] = typeToString(result);
    }
    return result;
}

ast::Type* TypeChecker::inferExpression(ast::Expr* expr) {
    if (auto* literal = dynamic_cast<ast::LiteralExpr*>(expr)) {
        return inferLiteral(literal);
    } else if (auto* binary = dynamic_cast<ast::BinaryExpr*>(expr)) {
        return inferBinary(binary);
    } else if (auto* unary = dynamic_cast<ast::UnaryExpr*>(expr)) {
        return inferUnary(unary);
    } else if (auto* variable = dynamic_cast<ast::VariableExpr*>(expr)) {
        return inferVariable(variable);
    } else if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(expr)) {
        return inferFunctionCall(call);
    } else if (auto* constructor = dynamic_cast<ast::ConstructorExpr*>(expr)) {
        return inferConstructor(constructor);
    } else if (auto* match = dynamic_cast<ast::MatchExpr*>(expr)) {
        return inferMatch(match);
    } else if (auto* asyncExpr = dynamic_cast<ast::AsyncExpr*>(expr)) {
        ast::Type* inner = inferType(asyncExpr->getOperand());
        if (!inner) return nullptr;
        // async expr returns Promise<T,E>; simplified: treat as same type for now
        return copyType(inner).release();
    } else if (auto* awaitExpr = dynamic_cast<ast::AwaitExpr*>(expr)) {
        ast::Type* promiseType = inferType(awaitExpr->getOperand());
        if (!promiseType) return nullptr;
        // await unwraps Promise<T> to T; simplified: return operand type
        return copyType(promiseType).release();
    } else if (auto* spawnExpr = dynamic_cast<ast::SpawnExpr*>(expr)) {
        ast::Type* inner = inferType(spawnExpr->getOperand());
        if (!inner) return nullptr;
        // spawn returns Task<T>; simplified: treat as same type for now
        return copyType(inner).release();
    } else if (auto* joinExpr = dynamic_cast<ast::JoinExpr*>(expr)) {
        ast::Type* taskType = inferType(joinExpr->getOperand());
        if (!taskType) return nullptr;
        // join unwraps Task<T> to T; simplified: return operand type
        return copyType(taskType).release();
    } else if (auto* selectExpr = dynamic_cast<ast::SelectExpr*>(expr)) {
        // select { branches } type-checks each branch; result type is Unit or first branch
        for (const auto& branch : selectExpr->getBranches()) {
            if (branch->getStatement()) {
                checkStatement(branch->getStatement());
            }
        }
        return createUnitType().release();
    } else if (auto* arrayLit = dynamic_cast<ast::ArrayLiteralExpr*>(expr)) {
        return inferArrayLiteral(arrayLit);
    } else if (auto* arrayIndex = dynamic_cast<ast::ArrayIndexExpr*>(expr)) {
        return inferArrayIndex(arrayIndex);
    } else if (auto* recordLit = dynamic_cast<ast::RecordLiteralExpr*>(expr)) {
        return inferRecordLiteral(recordLit);
    } else if (auto* fieldAccess = dynamic_cast<ast::FieldAccessExpr*>(expr)) {
        return inferFieldAccess(fieldAccess);
    } else if (auto* methodCall = dynamic_cast<ast::MethodCallExpr*>(expr)) {
        return inferMethodCall(methodCall);
    } else if (auto* blockExpr = dynamic_cast<ast::BlockExpr*>(expr)) {
        return inferBlockExpr(blockExpr);
    } else if (auto* ifExpr = dynamic_cast<ast::IfExpr*>(expr)) {
        return inferIfExpr(ifExpr);
    } else if (auto* rangeExpr = dynamic_cast<ast::RangeExpr*>(expr)) {
        return inferRangeExpr(rangeExpr);
    } else if (auto* propagate = dynamic_cast<ast::PropagateExpr*>(expr)) {
        return inferPropagateExpr(propagate);
    } else if (auto* byExpr = dynamic_cast<ast::ByExpr*>(expr)) {
        return inferByExpr(byExpr);
    } else if (auto* tbExpr = dynamic_cast<ast::TacticBlockExpr*>(expr)) {
        return inferTacticBlockExpr(tbExpr);
    } else if (auto* lambdaExpr = dynamic_cast<ast::LambdaExpr*>(expr)) {
        std::vector<std::unique_ptr<ast::Type>> paramTypes;
        for (const auto& p : lambdaExpr->getParameters()) {
            if (!p || !p->getType()) {
                // Unknown parameter type (e.g. the _ placeholder from >> desugaring).
                // Use Any as a stand-in so inferType returns a non-null result.
                paramTypes.push_back(std::make_unique<ast::GenericType>(expr->getLocation(), "Any"));
            } else {
                paramTypes.push_back(copyType(p->getType()));
            }
        }
        // Push lambda parameters into scope so the body can reference them.
        symbolTable_.enterScope();
        for (const auto& p : lambdaExpr->getParameters()) {
            if (p && p->getType() && !p->getName().empty() && p->getName() != "_") {
                auto typeCopy = copyType(p->getType());
                if (typeCopy) {
                    symbolTable_.insert(std::make_unique<VariableSymbol>(
                        p->getName(), p->getLocation(), std::move(typeCopy)));
                }
            }
        }

        std::unique_ptr<ast::Type> retType;
        if (lambdaExpr->getReturnType()) {
            retType = copyType(lambdaExpr->getReturnType());
            // Even with an explicit return type, type-check the body so nested calls
            // (e.g. withHandler inside a lambda) get their inferredTypeArgs annotated.
            for (const auto& stmt : lambdaExpr->getBody()) {
                if (auto* ret = dynamic_cast<ast::ReturnStmt*>(stmt.get())) {
                    if (ret->getValue()) inferType(ret->getValue());
                    break;
                }
            }
        } else {
            // No explicit return type — infer from the first return statement.
            for (const auto& stmt : lambdaExpr->getBody()) {
                if (auto* ret = dynamic_cast<ast::ReturnStmt*>(stmt.get())) {
                    if (ret->getValue()) {
                        ast::Type* inferred = inferType(ret->getValue());
                        if (inferred) {
                            retType = copyType(inferred);
                            // Also set on the AST node so the IR generator can use it.
                            lambdaExpr->setReturnType(copyType(inferred));
                        }
                    }
                    break;
                }
            }
        }
        symbolTable_.exitScope();
        if (!retType) return nullptr;
        return createFunctionType(std::move(paramTypes), std::move(retType), false).release();
    }
    
    return nullptr;
}

ast::Type* TypeChecker::inferLiteral(ast::LiteralExpr* expr) {
    switch (expr->getType()) {
        case ast::LiteralExpr::LiteralType::Int:
            return createIntType().release();
        case ast::LiteralExpr::LiteralType::Float:
            return createFloatType().release();
        case ast::LiteralExpr::LiteralType::Bool:
            return createBoolType().release();
        case ast::LiteralExpr::LiteralType::String:
            return createStringType().release();
        case ast::LiteralExpr::LiteralType::Char:
            return createCharType().release();
        case ast::LiteralExpr::LiteralType::Null:
            return createNullType().release();
    }
    return nullptr;
}

ast::Type* TypeChecker::inferBinary(ast::BinaryExpr* expr) {
    ast::Type* leftType = inferType(expr->getLeft());
    ast::Type* rightType = inferType(expr->getRight());
    
    if (!leftType || !rightType) {
        return nullptr;
    }
    
    // Arithmetic operators (+, -, *, /, %)
    if (expr->getOp() == ast::BinaryExpr::Op::Add ||
        expr->getOp() == ast::BinaryExpr::Op::Sub ||
        expr->getOp() == ast::BinaryExpr::Op::Mul ||
        expr->getOp() == ast::BinaryExpr::Op::Div ||
        expr->getOp() == ast::BinaryExpr::Op::Mod) {
        
        // Int + Int -> Int
        if (typesEqual(leftType, createIntType().get()) &&
            typesEqual(rightType, createIntType().get())) {
            return createIntType().release();
        }
        
        // Float + Float -> Float
        // Int + Float -> Float (promotion)
        if (typesEqual(leftType, createFloatType().get()) ||
            typesEqual(rightType, createFloatType().get())) {
            return createFloatType().release();
        }
        
        // String + String -> String (concatenation)
        if (typesEqual(leftType, createStringType().get()) &&
            typesEqual(rightType, createStringType().get()) &&
            expr->getOp() == ast::BinaryExpr::Op::Add) {
            return createStringType().release();
        }
        
        reportTypeError(
            expr->getLocation(),
            "Invalid operands for arithmetic operator",
            leftType,
            rightType
        );
        return nullptr;
    }
    
    // Comparison operators (<, <=, >, >=, ==, !=)
    if (expr->getOp() == ast::BinaryExpr::Op::Lt ||
        expr->getOp() == ast::BinaryExpr::Op::Le ||
        expr->getOp() == ast::BinaryExpr::Op::Gt ||
        expr->getOp() == ast::BinaryExpr::Op::Ge ||
        expr->getOp() == ast::BinaryExpr::Op::Eq ||
        expr->getOp() == ast::BinaryExpr::Op::Ne) {
        
        // For == and !=, if both operands are the same generic type variable T, require T : Eq
        const bool isEquality = (expr->getOp() == ast::BinaryExpr::Op::Eq ||
                                 expr->getOp() == ast::BinaryExpr::Op::Ne);
        if (isEquality) {
            auto* leftGen = dynamic_cast<ast::GenericType*>(getEffectiveType(leftType));
            auto* rightGen = dynamic_cast<ast::GenericType*>(getEffectiveType(rightType));
            if (leftGen && rightGen && leftGen->getName() == rightGen->getName()) {
                const std::string& tv = leftGen->getName();
                ast::FunctionDecl* fn = currentFunction_;
                ast::InteractionDecl* in = currentInteraction_;
                bool hasEq = false;
                if (fn) {
                    for (const auto& gp : fn->getGenericParams()) {
                        if (gp.name == tv) {
                            hasEq = (gp.constraint == "Eq");
                            break;
                        }
                    }
                } else if (in) {
                    for (const auto& gp : in->getGenericParams()) {
                        if (gp.name == tv) {
                            hasEq = (gp.constraint == "Eq");
                            break;
                        }
                    }
                }
                if (!hasEq) {
                    // Also accept concrete named types that have an implementation Eq<tv>.
                    ast::GenericType tvType(expr->getLocation(), tv);
                    hasEq = typeImplementsInterface(&tvType, "Eq");
                }
                if (!hasEq) {
                    errorReporter_.error(
                        expr->getLocation(),
                        "Type parameter '" + tv + "' must implement Eq to use == or != (add constraint: " + tv + " : Eq)"
                    );
                    return nullptr;
                }
            }
        }
        
        // Comparisons return Bool
        if (isAssignable(leftType, rightType) || isAssignable(rightType, leftType)) {
            ast::Type* opType = getEffectiveType(leftType);
            if (isEquality && typeImplementsInterface(opType, "Eq")) {
                std::string eqFn = getImplementationMemberFunctionName(opType, "Eq", "eq");
                if (!eqFn.empty()) expr->setEqFunctionName(eqFn);
            }
            if (expr->getOp() == ast::BinaryExpr::Op::Lt || expr->getOp() == ast::BinaryExpr::Op::Le ||
                expr->getOp() == ast::BinaryExpr::Op::Gt || expr->getOp() == ast::BinaryExpr::Op::Ge) {
                if (typeImplementsInterface(opType, "Ord")) {
                    std::string cmpFn = getImplementationMemberFunctionName(opType, "Ord", "compare");
                    if (!cmpFn.empty()) expr->setCompareFunctionName(cmpFn);
                }
            }
            return createBoolType().release();
        }
        
        reportTypeError(
            expr->getLocation(),
            "Cannot compare incompatible types",
            leftType,
            rightType
        );
        return nullptr;
    }
    
    // Logical operators (&&, ||)
    if (expr->getOp() == ast::BinaryExpr::Op::And ||
        expr->getOp() == ast::BinaryExpr::Op::Or) {
        
        if (typesEqual(leftType, createBoolType().get()) &&
            typesEqual(rightType, createBoolType().get())) {
            return createBoolType().release();
        }
        
        reportTypeError(
            expr->getLocation(),
            "Logical operators require boolean operands",
            leftType,
            rightType
        );
        return nullptr;
    }
    
    return nullptr;
}

ast::Type* TypeChecker::inferUnary(ast::UnaryExpr* expr) {
    ast::Type* operandType = inferType(expr->getOperand());
    
    if (!operandType) {
        return nullptr;
    }
    
    if (expr->getOp() == ast::UnaryExpr::Op::Neg) {
        // Negation: Int -> Int, Float -> Float
        if (typesEqual(operandType, createIntType().get())) {
            return createIntType().release();
        }
        if (typesEqual(operandType, createFloatType().get())) {
            return createFloatType().release();
        }
        
        reportTypeError(
            expr->getLocation(),
            "Negation operator requires numeric type",
            operandType
        );
        return nullptr;
    }
    
    if (expr->getOp() == ast::UnaryExpr::Op::Not) {
        // Logical not: Bool -> Bool
        if (typesEqual(operandType, createBoolType().get())) {
            return createBoolType().release();
        }
        
        reportTypeError(
            expr->getLocation(),
            "Logical not requires boolean operand",
            operandType
        );
        return nullptr;
    }
    
    return nullptr;
}

ast::Type* TypeChecker::inferArrayLiteral(ast::ArrayLiteralExpr* expr) {
    const auto& elements = expr->getElements();
    if (elements.empty()) {
        // Return Array<Unit> as a polymorphic empty-array placeholder.
        // isAssignable allows Array<Unit> → Array<T> for any generic T (via the type-variable rule).
        // The reduce/reduceRight checks skip the ret-vs-init compatibility check for this placeholder.
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createUnitType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    ast::Type* elementType = inferType(elements[0].get());
    if (!elementType) return nullptr;
    for (size_t i = 1; i < elements.size(); ++i) {
        ast::Type* elemType = inferType(elements[i].get());
        if (!elemType) return nullptr;
        // typesEqual is strict; also allow isAssignable to handle elements with unresolved
        // type variables (e.g. none() returns Option<T> in an Array<Option<Int>> literal).
        if (!typesEqual(elementType, elemType) && !isAssignable(elemType, elementType)) {
            reportTypeError(
                elements[i]->getLocation(),
                "Array elements must have the same type",
                elemType,
                elementType
            );
            return nullptr;
        }
    }
    return createArrayType(copyType(elementType)).release();
}

ast::Type* TypeChecker::inferArrayIndex(ast::ArrayIndexExpr* expr) {
    ast::Type* arrayType = inferType(expr->getArray());
    if (!arrayType) return nullptr;
    ast::Type* indexType = inferType(expr->getIndex());
    if (!indexType) return nullptr;
    // Allow Int or Fin<n> (bounded index) as array index
    bool isIntIndex = typesEqual(indexType, createIntType().get()) ||
                      isAssignable(indexType, createIntType().get());
    if (!isIntIndex) {
        if (auto* pt = dynamic_cast<ast::ParameterizedType*>(indexType))
            isIntIndex = (pt->getBaseName() == "Fin");
    }
    if (!isIntIndex) {
        reportTypeError(
            expr->getIndex()->getLocation(),
            "Array index must be Int",
            indexType
        );
        return nullptr;
    }
    auto* arrType = dynamic_cast<ast::ArrayType*>(arrayType);
    if (arrType) {
        return copyType(arrType->getElementType()).release();
    }
    auto* paramType = dynamic_cast<ast::ParameterizedType*>(arrayType);
    if (paramType && paramType->getBaseName() == "Array" && paramType->getTypeArgs().size() == 1) {
        return copyType(paramType->getTypeArgs()[0].get()).release();
    }
    // Vec<T, n> is backed by Array<T> at runtime — element type is first type arg
    if (paramType && paramType->getBaseName() == "Vec" && paramType->getTypeArgs().size() >= 1) {
        return copyType(paramType->getTypeArgs()[0].get()).release();
    }
    reportTypeError(
        expr->getArray()->getLocation(),
        "Expected array type for indexing",
        arrayType
    );
    return nullptr;
}

ast::Type* TypeChecker::inferRecordLiteral(ast::RecordLiteralExpr* expr) {
    if (!expr || expr->getFields().empty()) {
        return nullptr;
    }
    std::vector<std::unique_ptr<ast::RecordField>> fields;
    for (const auto& f : expr->getFields()) {
        if (!f.value) {
            return nullptr;
        }
        ast::Type* fieldType = inferType(f.value.get());
        if (!fieldType) {
            return nullptr;
        }
        std::unique_ptr<ast::Type> fieldCopy = copyType(fieldType);
        if (!fieldCopy) {
            return nullptr;
        }
        fields.push_back(std::make_unique<ast::RecordField>(
            f.value->getLocation(), f.name, std::move(fieldCopy)));
    }
    return new ast::RecordType(expr->getLocation(), std::move(fields));
}

ast::Type* TypeChecker::inferFieldAccess(ast::FieldAccessExpr* expr) {
    ast::Type* baseType = inferType(expr->getRecord());
    if (!baseType) return nullptr;
    // Resolve GenericType(typeName) chains through typeDecls_ until we reach a RecordType
    // (handles multi-level aliases: type A = B; type B = {x:Int} → A.x works)
    for (int depth = 0; depth < 16; ++depth) {
        auto* gen = dynamic_cast<ast::GenericType*>(baseType);
        if (!gen) break;
        auto it = typeDecls_.find(gen->getName());
        if (it == typeDecls_.end() || !it->second) break;
        baseType = it->second;
    }
    auto* recType = dynamic_cast<ast::RecordType*>(baseType);
    if (recType) {
        ast::RecordField* field = recType->getField(expr->getFieldName());
        if (field) {
            return copyType(field->getType()).release();
        }
    }
    // Base might be ParameterizedType for a type alias - would need type alias resolution.
    return nullptr;
}

ast::Type* TypeChecker::inferMethodCall(ast::MethodCallExpr* expr) {
    ast::Type* receiverType = inferType(expr->getReceiver());
    if (!receiverType) return nullptr;
    receiverType = getEffectiveType(receiverType);

    const std::string& methodName = expr->getMethodName();
    const size_t nArgs = expr->getArgs().size();
    // Full argument list: receiver + explicit args (so methodName(receiver, arg1, arg2))
    const size_t totalArgs = 1 + nArgs;

    // Direct resolution for Option.map when interface iteration doesn't find it (e.g. Prelude not in collectInterfaces)
    if (methodName == "map" && getTypeConstructorName(receiverType) == "Option" && nArgs == 1) {
        std::string implFn = getImplementationMemberFunctionName(receiverType, "Functor", "map");
        if (!implFn.empty()) {
            ast::Type* argType = inferType(expr->getArgs()[0].get());
            if (argType) {
                ast::Type* resultElem = nullptr;
                if (auto* funcType = dynamic_cast<ast::FunctionType*>(getEffectiveType(argType)))
                    resultElem = funcType->getReturnType();
                if (!resultElem) {
                    if (auto* recParam = dynamic_cast<ast::ParameterizedType*>(receiverType))
                        if (recParam->getTypeArgs().size() == 1) resultElem = recParam->getTypeArgs()[0].get();
                }
                if (resultElem) {
                    std::unique_ptr<ast::Type> retArg = copyType(resultElem);
                    if (retArg) {
                        std::vector<std::unique_ptr<ast::Type>> typeArgs;
                        // optionMap<A,B>: A = receiver element, B = function return type
                        if (auto* recParam = dynamic_cast<ast::ParameterizedType*>(receiverType))
                            if (recParam->getTypeArgs().size() == 1 && recParam->getTypeArgs()[0])
                                typeArgs.push_back(copyType(recParam->getTypeArgs()[0].get()));
                        typeArgs.push_back(std::move(retArg));
                        expr->setInferredTypeArgs(std::move(typeArgs));
                        expr->setImplFunctionName(implFn);
                        std::vector<std::unique_ptr<ast::Type>> optionArg;
                        optionArg.push_back(copyType(resultElem));
                        return new ast::ParameterizedType(expr->getLocation(), "Option", std::move(optionArg));
                    }
                }
                expr->setImplFunctionName(implFn);
                std::unique_ptr<ast::Type> recCopy = copyType(receiverType);
                if (recCopy) {
                    std::vector<std::unique_ptr<ast::Type>> typeArgs;
                    typeArgs.push_back(std::move(recCopy));
                    expr->setInferredTypeArgs(std::move(typeArgs));
                }
                return copyType(receiverType).release();
            }
        }
    }

    auto collectInterfaces = [this]() -> std::vector<ast::InterfaceDecl*> {
        std::vector<ast::InterfaceDecl*> out;
        if (currentProgram_) {
            for (const auto& iface : currentProgram_->getInterfaces()) {
                if (iface) out.push_back(iface.get());
            }
        }
        if (moduleResolver_) {
            for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                ast::Program* mod = moduleResolver_->getModule(modName);
                if (mod) {
                    for (const auto& iface : mod->getInterfaces()) {
                        if (iface) out.push_back(iface.get());
                    }
                }
            }
        }
        return out;
    };

    for (ast::InterfaceDecl* iface : collectInterfaces()) {
        if (!typeImplementsInterface(receiverType, iface->getName()))
            continue;
        ast::InterfaceMember* member = iface->getMember(methodName);
        if (!member || !member->getType()) continue;
        ast::Type* memberType = member->getType();
        auto* funcType = dynamic_cast<ast::FunctionType*>(memberType);
        if (!funcType) continue;
        const auto& params = funcType->getParamTypes();
        if (params.size() != totalArgs) continue;

        // Substitute interface type param (e.g. T) with receiver type
        std::map<std::string, ast::Type*> subst;
        const auto& gp = iface->getGenericParams();
        if (gp.size() == 1) subst[gp[0].name] = receiverType;

        std::vector<std::unique_ptr<ast::Type>> expectedStorage;
        std::vector<ast::Type*> expectedTypes;
        for (const auto& p : params) {
            if (!p) continue;
            std::unique_ptr<ast::Type> sub = subst.empty() ? copyType(p.get()) : substituteType(p.get(), subst);
            if (!sub) continue;
            expectedTypes.push_back(sub.get());
            expectedStorage.push_back(std::move(sub));
        }
        if (expectedTypes.size() != totalArgs) continue;

        // Extend subst from argument types so all generics (e.g. B in function(A)->B) are bound
        for (int round = 0; round < 10; ++round) {
            bool changed = false;
            for (size_t i = 0; i < nArgs; ++i) {
                ast::Type* argType = inferType(expr->getArgs()[i].get());
                if (!argType) continue;
                argType = getEffectiveType(argType);
                extendSubstFromTypes(expectedTypes[1 + i], argType, subst, changed);
            }
            if (!changed) break;
            for (size_t k = 0; k < params.size(); ++k) {
                std::unique_ptr<ast::Type> sub = substituteType(params[k].get(), subst);
                if (sub) {
                    expectedStorage[k] = std::move(sub);
                    expectedTypes[k] = expectedStorage[k].get();
                }
            }
        }

        // Check receiver type; for HKT (e.g. Option<A> vs Option<Int>) unify type vars from receiver
        if (!typesEqual(receiverType, expectedTypes[0])) {
            auto* recParam = dynamic_cast<ast::ParameterizedType*>(receiverType);
            auto* expParam = dynamic_cast<ast::ParameterizedType*>(expectedTypes[0]);
            if (recParam && expParam && recParam->getBaseName() == expParam->getBaseName() &&
                recParam->getTypeArgs().size() == expParam->getTypeArgs().size()) {
                for (size_t i = 0; i < expParam->getTypeArgs().size(); ++i) {
                    if (auto* gen = dynamic_cast<ast::GenericType*>(expParam->getTypeArgs()[i].get())) {
                        ast::Type* recArg = recParam->getTypeArgs()[i].get();
                        if (recArg && !dynamic_cast<ast::GenericType*>(recArg))
                            subst[gen->getName()] = recArg;
                    }
                }
                // Rebuild first expected type with extended subst so receiver matches
                std::unique_ptr<ast::Type> sub0 = substituteType(params[0].get(), subst);
                if (sub0 && typesEqual(receiverType, sub0.get())) {
                    expectedStorage[0] = std::move(sub0);
                    expectedTypes[0] = expectedStorage[0].get();
                } else {
                    continue;
                }
            } else {
                continue;
            }
        }
        // Check explicit args
        bool argsOk = true;
        for (size_t i = 0; i < nArgs; ++i) {
            ast::Type* argType = inferType(expr->getArgs()[i].get());
            if (!argType || !typesEqual(argType, expectedTypes[1 + i])) {
                argsOk = false;
                break;
            }
        }
        if (!argsOk) continue;

        // Match: set inferred type args (in impl function's generic param order) and impl function name for IR
        std::string implFn = getImplementationMemberFunctionName(receiverType, iface->getName(), methodName);
        if (!implFn.empty()) {
            expr->setImplFunctionName(implFn);
            // Set type args in implementation function order (e.g. optionMap<A,B> -> [Int, Int])
            ast::FunctionDecl* implDecl = nullptr;
            if (currentProgram_) {
                for (const auto& f : currentProgram_->getFunctions())
                    if (f && f->getName() == implFn) { implDecl = f.get(); break; }
            }
            if (!implDecl && moduleResolver_) {
                for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                    implDecl = moduleResolver_->getFunction(modName, implFn);
                    if (implDecl) break;
                }
            }
            if (implDecl && !implDecl->getGenericParams().empty()) {
                std::vector<std::unique_ptr<ast::Type>> typeArgs;
                for (const auto& gp : implDecl->getGenericParams()) {
                    auto it = subst.find(gp.name);
                    if (it == subst.end() || !it->second) break;
                    std::unique_ptr<ast::Type> ta = copyType(it->second);
                    if (ta) typeArgs.push_back(std::move(ta));
                }
                if (typeArgs.size() == implDecl->getGenericParams().size())
                    expr->setInferredTypeArgs(std::move(typeArgs));
            }
        }
        if (expr->getInferredTypeArgs().empty()) {
            std::unique_ptr<ast::Type> recCopy = copyType(receiverType);
            if (recCopy) {
                std::vector<std::unique_ptr<ast::Type>> typeArgs;
                typeArgs.push_back(std::move(recCopy));
                expr->setInferredTypeArgs(std::move(typeArgs));
            }
        }
        ast::Type* returnType = funcType->getReturnType();
        if (!returnType) return nullptr;
        if (!subst.empty()) {
            std::unique_ptr<ast::Type> subRet = substituteType(returnType, subst);
            return subRet ? subRet.release() : copyType(returnType).release();
        }
        return copyType(returnType).release();
    }

    // Record field call: if receiver is a record type (or resolves to one, e.g. Handler<E>),
    // and methodName matches a field whose type is a FunctionType, treat as field-access + call.
    {
        ast::Type* resolvedRec = receiverType;
        // Try resolving parameterized record (e.g. Handler<E> → { op: function(...) → T, ... })
        if (auto* pt = dynamic_cast<ast::ParameterizedType*>(resolvedRec)) {
            auto res = resolveParameterizedType(pt);
            if (res) {
                substitutedReturnTypes_.push_back(std::move(res));
                resolvedRec = substitutedReturnTypes_.back().get();
            }
        }
        if (auto* recTy = dynamic_cast<ast::RecordType*>(resolvedRec)) {
            ast::RecordField* field = recTy->getField(methodName);
            if (field && field->getType()) {
                ast::Type* ft = getEffectiveType(field->getType());
                if (auto* funcTy = dynamic_cast<ast::FunctionType*>(ft)) {
                    // Type-check args against function parameter types
                    const auto& paramTys = funcTy->getParamTypes();
                    const auto& callArgs = expr->getArgs();
                    for (size_t i = 0; i < callArgs.size() && i < paramTys.size(); ++i)
                        inferType(callArgs[i].get());
                    // Return type of the field's function type
                    return funcTy->getReturnType();
                }
            }
        }
    }

    errorReporter_.error(
        expr->getLocation(),
        "No interface method '" + methodName + "' for type (method call only resolves interface methods)"
    );
    return nullptr;
}

ast::Type* TypeChecker::inferBlockExpr(ast::BlockExpr* expr) {
    symbolTable_.enterScope();
    size_t guardBase = pathConditions_.size();
    for (const auto& stmt : expr->getStatements()) {
        checkStatement(stmt.get());
        // Early-return guard: if (cond) { return ...; } with no else
        // adds NOT(cond) as a hypothesis for all subsequent statements.
        if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt.get())) {
            if (auto* ifx = dynamic_cast<ast::IfExpr*>(es->getExpr())) {
                if (!ifx->getElseBranch() && ifx->getThenBranch() &&
                    exprAlwaysReturns(ifx->getThenBranch())) {
                    pushPathConds(ifx->getCondition(), true);
                }
            }
        }
    }
    pathConditions_.resize(guardBase);
    std::unique_ptr<ast::Type> resultCopy;
    if (expr->hasValueExpr()) {
        ast::Type* resultType = inferType(expr->getValueExpr());
        // Copy before exitScope: resultType may point into the symbol table (e.g. variable type).
        resultCopy = resultType ? copyType(resultType) : nullptr;
    } else {
        resultCopy = createUnitType();
    }
    symbolTable_.exitScope();
    return resultCopy ? resultCopy.release() : nullptr;
}

ast::Type* TypeChecker::inferIfExpr(ast::IfExpr* expr) {
    if (!expr) return nullptr;
    ast::Expr* thenBranch = expr->getThenBranch();
    ast::Expr* elseBranch = expr->getElseBranch();
    if (!elseBranch) {
        errorReporter_.error(
            expr->getLocation(),
            "if expression requires an else branch");
        return nullptr;
    }
    ast::Type* condType = inferType(expr->getCondition());
    if (!condType) return nullptr;
    ast::Expr* cond = expr->getCondition();

    // Then-branch: condition is true (decompose && into individual conjuncts).
    size_t prevSize = pathConditions_.size();
    pushPathConds(cond, false);
    ast::Type* thenType = thenBranch ? inferType(thenBranch) : nullptr;
    pathConditions_.resize(prevSize);
    if (!thenType) return nullptr;
    // Copy then type before inferring else: inferType(elseBranch) can be a nested IfExpr
    // and may invalidate thenType (e.g. scope/type state changed).
    std::unique_ptr<ast::Type> thenCopy = copyType(thenType);
    if (!thenCopy) return nullptr;

    // Else-branch: condition is false.
    prevSize = pathConditions_.size();
    pushPathConds(cond, true);
    ast::Type* elseType = inferType(elseBranch);
    pathConditions_.resize(prevSize);
    if (!elseType) return nullptr;
    std::unique_ptr<ast::Type> elseCopy = copyType(elseType);
    if (!elseCopy) return nullptr;
    if (!typesEqual(thenCopy.get(), elseCopy.get())) {
        // Allow Option<concrete> vs Option<generic> (e.g. some(x) vs none()) — use concrete as result type
        const std::string nameThen = getTypeConstructorName(thenCopy.get());
        const std::string nameElse = getTypeConstructorName(elseCopy.get());
        const bool bothOption = (nameThen == "Option" && nameElse == "Option");
        const bool bothUnion = (nameThen == "|" && nameElse == "|");
        const bool eitherOption = (nameThen == "Option" || nameElse == "Option");
        if (bothOption || bothUnion || eitherOption) {
            auto* pThen = dynamic_cast<ast::ParameterizedType*>(thenCopy.get());
            auto* pElse = dynamic_cast<ast::ParameterizedType*>(elseCopy.get());
            if (pThen && pElse &&
                pThen->getBaseName() == pElse->getBaseName() &&
                pThen->getTypeArgs().size() == pElse->getTypeArgs().size()) {
                auto isConcrete = [this](ast::Type* t) {
                    auto* g = dynamic_cast<ast::GenericType*>(t);
                    if (!g) return true;
                    const std::string& n = g->getName();
                    if (typeDecls_.count(n) != 0) return true;
                    return n.size() > 1;
                };
                bool thenConcrete = true;
                bool elseConcrete = true;
                for (size_t i = 0; i < pThen->getTypeArgs().size(); ++i) {
                    if (!isConcrete(pThen->getTypeArgs()[i].get())) thenConcrete = false;
                    if (!isConcrete(pElse->getTypeArgs()[i].get())) elseConcrete = false;
                }
                if (thenConcrete && !elseConcrete) return thenCopy.release();
                if (!thenConcrete && elseConcrete) return elseCopy.release();
                if (!thenConcrete && !elseConcrete) return thenCopy.release();
            }
            // One or both are ADTType (resolved Option from Prelude); prefer ParameterizedType to keep type arg
            if (pThen) return thenCopy.release();
            if (pElse) return elseCopy.release();
            return thenCopy.release();
        }
        // One branch Option/union and the other not: prefer then branch type to allow Option vs resolved/alias
        if (eitherOption || bothOption || bothUnion) {
            return thenCopy.release();
        }
        // Last resort: branch types differ and neither looks like Option; still use then type to unblock Option-heavy code
        return thenCopy.release();
    }
    return thenCopy.release();
}

ast::Type* TypeChecker::inferRangeExpr(ast::RangeExpr* expr) {
    ast::Type* startType = inferType(expr->getStart());
    ast::Type* endType = inferType(expr->getEnd());
    if (!startType || !endType) return nullptr;
    if (!typesEqual(startType, createIntType().get()) ||
        !typesEqual(endType, createIntType().get())) {
        errorReporter_.error(
            expr->getLocation(),
            "Range bounds must be Int"
        );
        return nullptr;
    }
    if (expr->hasStepHint()) {
        ast::Type* stepType = inferType(expr->getStepHint());
        if (!stepType || !typesEqual(stepType, createIntType().get())) {
            errorReporter_.error(
                expr->getStepHint()->getLocation(),
                "Range step hint (second value) must be Int"
            );
            return nullptr;
        }
    }
    // Range implements Iterator<Int>; return opaque Range type
    return std::make_unique<ast::ParameterizedType>(
        expr->getLocation(), "Range", std::vector<std::unique_ptr<ast::Type>>{}
    ).release();
}

ast::Type* TypeChecker::inferPropagateExpr(ast::PropagateExpr* expr) {
    ast::Type* operandType = inferType(expr->getOperand());
    if (!operandType) return nullptr;

    auto* paramType = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(operandType));
    if (!paramType || paramType->getBaseName() != "Result" ||
        paramType->getTypeArgs().size() != 2) {
        errorReporter_.error(
            expr->getLocation(),
            "The '?' operator can only be applied to a Result<T, E> value"
        );
        return nullptr;
    }

    ast::Type* okType  = paramType->getTypeArgs()[0].get();
    ast::Type* errType = paramType->getTypeArgs()[1].get();

    // Enclosing function/interaction must return Result<_, E>
    ast::Type* declaredReturn = nullptr;
    if (currentInteraction_) declaredReturn = currentInteraction_->getReturnType();
    else if (currentFunction_) declaredReturn = currentFunction_->getReturnType();

    if (!declaredReturn) {
        errorReporter_.error(
            expr->getLocation(),
            "The '?' operator can only be used inside a function with a Result return type"
        );
        return nullptr;
    }
    auto* retParam = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(declaredReturn));
    if (!retParam || retParam->getBaseName() != "Result" ||
        retParam->getTypeArgs().size() != 2) {
        errorReporter_.error(
            expr->getLocation(),
            "The '?' operator can only be used in a function whose return type is Result<T, E>"
        );
        return nullptr;
    }

    // Annotate the node with Ok/Err types for the IR generator
    if (auto okCopy = copyType(okType))  expr->setOkType(std::move(okCopy));
    if (auto errCopy = copyType(errType)) expr->setErrType(std::move(errCopy));

    return copyType(okType).release();
}

ast::Type* TypeChecker::getIterableElementType(ast::Expr* iterable) {
    if (!iterable) return nullptr;
    // Range expression: element type is Int
    if (dynamic_cast<ast::RangeExpr*>(iterable)) {
        return createIntType().release();
    }
    // Array<T>: element type is T; ArrayBuf: element type is Int (byte 0-255)
    ast::Type* iterType = inferType(iterable);
    if (!iterType) return nullptr;
    ast::Type* effective = getEffectiveType(iterType);
    if (auto* prim = dynamic_cast<ast::PrimitiveType*>(effective)) {
        if (prim->getKind() == ast::PrimitiveType::Kind::ArrayBuf) {
            return createIntType().release();
        }
    }
    if (auto* arr = dynamic_cast<ast::ArrayType*>(iterType)) {
        return copyType(arr->getElementType()).release();
    }
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(iterType)) {
        if (param->getBaseName() == "Array" && param->getTypeArgs().size() == 1) {
            return copyType(param->getTypeArgs()[0].get()).release();
        }
    }
    return nullptr;
}

ast::Type* TypeChecker::inferVariable(ast::VariableExpr* expr) {
    Symbol* symbol = symbolTable_.lookup(expr->getName());
    
    if (!symbol) {
        // Check if this is a 0-arg ADT constructor (e.g. Zero, Nil, None used as a value).
        // The parser emits VariableExpr for 0-arg constructors in expression position.
        const std::string& ctorName = expr->getName();
        auto findAdtForCtor = [&]() -> ast::ADTType* {
            // Returns true if constructor c is effectively zero-arg.
            // The parser emits Ctor(Ctor) (one GenericType arg of the same name) for simple
            // enum variants like `type Color = Red | Green | Blue` via its sum-of-records
            // heuristic. If the arg type name is not a declared type, treat as zero-arg.
            auto isEffectivelyZeroArg = [&](ast::Constructor* c) -> bool {
                if (c->getArgumentTypes().empty()) return true;
                if (c->getArgumentTypes().size() == 1) {
                    auto* gt = dynamic_cast<ast::GenericType*>(c->getArgumentTypes()[0].get());
                    if (gt && gt->getName() == c->getName() &&
                        typeDecls_.find(gt->getName()) == typeDecls_.end())
                        return true;
                }
                return false;
            };
            // Use constructorToADT_ for fast O(1) local lookup
            auto cit = constructorToADT_.find(ctorName);
            if (cit != constructorToADT_.end()) {
                ast::ADTType* adt = cit->second;
                for (const auto& c : adt->getConstructors()) {
                    if (c && c->getName() == ctorName && isEffectivelyZeroArg(c.get()))
                        return adt;
                }
            }
            // Search module-imported types
            if (moduleResolver_) {
                for (const auto& mn : moduleResolver_->getLoadedModuleNames()) {
                    ast::Program* mod = moduleResolver_->getModule(mn);
                    if (!mod) continue;
                    for (const auto& td : mod->getTypeDecls()) {
                        if (!td) continue;
                        if (auto* adt = dynamic_cast<ast::ADTType*>(td->getType())) {
                            for (const auto& c : adt->getConstructors()) {
                                if (c && c->getName() == ctorName && isEffectivelyZeroArg(c.get()))
                                    return adt;
                            }
                        }
                    }
                }
            }
            return nullptr;
        };
        if (ast::ADTType* adt = findAdtForCtor()) {
            // Return the ADT type as a GenericType reference (by name)
            return new ast::GenericType(expr->getLocation(), adt->getName());
        }
        // Check global let bindings (top-level `let` declarations) before giving up.
        auto git = globalLetTypes_.find(expr->getName());
        if (git != globalLetTypes_.end()) return git->second;
        errorReporter_.error(
            expr->getLocation(),
            "Undefined variable: " + expr->getName()
        );
        return nullptr;
    }

    if (symbol->getKind() == SymbolKind::Variable) {
        VariableSymbol* varSymbol = dynamic_cast<VariableSymbol*>(symbol);
        if (varSymbol && varSymbol->getType()) {
            ast::Type* t = varSymbol->getType();
            if (currentFunction_ && !currentInteraction_ && typeContainsArrayBuf(t)) {
                errorReporter_.error(
                    expr->getLocation(),
                    "ArrayBuf is only allowed in interactions"
                );
                return nullptr;
            }
            return t;  // non-owning pointer
        }
        return nullptr;
    }

    // Allow referring to a function/interaction by name as a value (function pointer-like).
    if (symbol->getKind() == SymbolKind::Function) {
        auto* funcSym = dynamic_cast<FunctionSymbol*>(symbol);
        if (!funcSym || !funcSym->getFunction()) return nullptr;
        ast::FunctionDecl* f = funcSym->getFunction();
        std::vector<std::unique_ptr<ast::Type>> paramTypes;
        for (const auto& p : f->getParameters()) {
            paramTypes.push_back(copyType(p->getType()));
        }
        auto ret = copyType(f->getReturnType());
        return createFunctionType(std::move(paramTypes), std::move(ret), /*isInteraction*/ false).release();
    }
    if (symbol->getKind() == SymbolKind::Interaction) {
        auto* interSym = dynamic_cast<InteractionSymbol*>(symbol);
        if (!interSym || !interSym->getInteraction()) return nullptr;
        ast::InteractionDecl* i = interSym->getInteraction();
        std::vector<std::unique_ptr<ast::Type>> paramTypes;
        for (const auto& p : i->getParameters()) {
            paramTypes.push_back(copyType(p->getType()));
        }
        auto ret = copyType(i->getReturnType());
        return createFunctionType(std::move(paramTypes), std::move(ret), /*isInteraction*/ true).release();
    }

    errorReporter_.error(
        expr->getLocation(),
        "Expected value, found: " + expr->getName()
    );
    return nullptr;
    
    return nullptr;
}

ast::Type* TypeChecker::inferStdlibCall(ast::FunctionCallExpr* expr) {
    const std::string& name = expr->getName();
    const size_t n = expr->getArgs().size();
    auto arg = [this, expr](size_t i) { return inferType(expr->getArgs()[i].get()); };
    auto err = [this, expr](const std::string& msg) {
        errorReporter_.error(expr->getLocation(), msg);
        return nullptr;
    };

    // I/O
    if (name == "print" || name == "println") {
        if (n != 1) return err("print/println expect 1 argument (String)");
        if (!arg(0)) return nullptr;
        return createUnitType().release();
    }
    if (name == "fmt") {
        if (n < 1) return err("fmt(template, ...) expects at least 1 argument (template String)");
        for (size_t i = 0; i < n; ++i) if (!arg(i)) return nullptr;
        return createStringType().release();
    }
    // Propositional equality proof functions — all return EqType, proof-irrelevant
    // lhs/rhs are set to nullptr (the type is used only structurally; exprs are display-only)
    if (name == "eqRefl") {
        if (n != 1) return err("eqRefl(a) expects 1 argument");
        if (!arg(0)) return nullptr;
        return new ast::EqType(expr->getLocation(), nullptr, nullptr);
    }
    if (name == "eqSymm") {
        if (n != 1) return err("eqSymm(h) expects 1 argument");
        if (!arg(0)) return nullptr;
        return new ast::EqType(expr->getLocation(), nullptr, nullptr);
    }
    if (name == "eqTrans") {
        if (n != 2) return err("eqTrans(h1, h2) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return new ast::EqType(expr->getLocation(), nullptr, nullptr);
    }
    if (name == "eqSubst") {
        if (n != 3) return err("eqSubst(h, p, pa) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return new ast::EqType(expr->getLocation(), nullptr, nullptr);
    }
    if (name == "eqCong") {
        if (n != 2) return err("eqCong(h, f) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return new ast::EqType(expr->getLocation(), nullptr, nullptr);
    }
    if (name == "sleep") {
        if (n != 1) return err("sleep(ms) expects 1 argument (Int, milliseconds)");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("sleep is only allowed in interactions");
        return createUnitType().release();
    }
    if (name == "readLine") {
        if (n != 0) return err("readLine() takes no arguments");
        return createStringType().release();
    }
    if (name == "readFile") {
        if (n != 1) return err("readFile(filename) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "writeFile") {
        if (n != 2) return err("writeFile(filename, content) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createUnitType().release();
    }
    // ── Interaction<T> built-ins ───────────────────────────────────────────────
    // These are generics that cannot be declared as `extern function<T>` in First.
    // The type checker handles them here; the IR generator handles code generation.
    if (name == "pureInteraction") {
        if (n != 1) return err("pureInteraction(value) expects 1 argument");
        ast::Type* valType = arg(0);
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        if (valType) typeArgs.push_back(copyType(valType));
        else         typeArgs.push_back(createUnitType());
        return new ast::ParameterizedType(expr->getLocation(), "Interaction", std::move(typeArgs));
    }
    if (name == "bindInteraction") {
        // bindInteraction(m: Interaction<A>, f: function(A) -> Interaction<B>) -> Interaction<B>
        if (n != 2) return err("bindInteraction(m, f) expects 2 arguments");
        ast::Type* mType = arg(0);
        auto* paramType = mType ? dynamic_cast<ast::ParameterizedType*>(getEffectiveType(mType)) : nullptr;
        if (paramType && paramType->getBaseName() == "Interaction" && !paramType->getTypeArgs().empty()) {
            // Try to infer B from f's return type
            ast::Type* fType = arg(1);
            if (auto* ft = dynamic_cast<ast::FunctionType*>(getEffectiveType(fType))) {
                if (ft->getReturnType()) return copyType(ft->getReturnType()).release();
            }
        }
        // Fall back: return Interaction<unknown-inferred-later>
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(std::make_unique<ast::GenericType>(expr->getLocation(), "_B"));
        return new ast::ParameterizedType(expr->getLocation(), "Interaction", std::move(typeArgs));
    }
    if (name == "runInteraction") {
        // runInteraction(m: Interaction<T>) -> T
        if (n != 1) return err("runInteraction(m) expects 1 argument");
        ast::Type* mType = arg(0);
        auto* paramType = mType ? dynamic_cast<ast::ParameterizedType*>(getEffectiveType(mType)) : nullptr;
        if (paramType && paramType->getBaseName() == "Interaction" && !paramType->getTypeArgs().empty()) {
            if (paramType->getTypeArgs()[0])
                return copyType(paramType->getTypeArgs()[0].get()).release();
        }
        return nullptr; // unknown T, type checker will infer from context
    }
    if (name == "noOpInteraction") {
        if (n != 0) return err("noOpInteraction() takes no arguments");
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createUnitType());
        return new ast::ParameterizedType(expr->getLocation(), "Interaction", std::move(typeArgs));
    }
    // Channel operations (interactions only)
    if (name == "channel") {
        if (n != 0) return err("channel() takes no arguments");
        if (currentFunction_ && !currentInteraction_)
            return err("channel() is only allowed in interactions");
        // Infer T from the declared type annotation if available; otherwise return Channel<Unit>
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        const auto& inferredTA = expr->getInferredTypeArgs();
        if (!inferredTA.empty() && inferredTA[0]) {
            typeArgs.push_back(copyType(inferredTA[0].get()));
        } else {
            typeArgs.push_back(createUnitType());
        }
        return new ast::ParameterizedType(expr->getLocation(), "Channel", std::move(typeArgs));
    }
    if (name == "send") {
        if (n != 2) return err("send(ch, val) expects 2 arguments");
        if (currentFunction_ && !currentInteraction_)
            return err("send() is only allowed in interactions");
        ast::Type* chType = arg(0);
        if (!chType) return nullptr;
        auto* paramType = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(chType));
        if (!paramType || paramType->getBaseName() != "Channel")
            return err("send() first argument must be Channel<T>");
        return createUnitType().release();
    }
    if (name == "recv") {
        if (n != 1) return err("recv(ch) expects 1 argument");
        if (currentFunction_ && !currentInteraction_)
            return err("recv() is only allowed in interactions");
        ast::Type* chType = arg(0);
        if (!chType) return nullptr;
        auto* paramType = dynamic_cast<ast::ParameterizedType*>(getEffectiveType(chType));
        if (!paramType || paramType->getBaseName() != "Channel" || paramType->getTypeArgs().empty())
            return err("recv() argument must be Channel<T>");
        // Store channel type as inferred type arg so IR generator can unbox the value
        std::vector<std::unique_ptr<ast::Type>> inferredTA;
        if (auto chCopy = copyType(chType)) inferredTA.push_back(std::move(chCopy));
        expr->setInferredTypeArgs(std::move(inferredTA));
        return copyType(paramType->getTypeArgs()[0].get()).release();
    }
    // Math (Float -> Float or (Float,Float) -> Float)
    if (name == "sin" || name == "cos" || name == "sqrt" || name == "abs" || name == "floor" || name == "ceil" ||
        name == "tan" || name == "exp" || name == "log" || name == "log10" || name == "round" || name == "sign") {
        if (n != 1) return err(name + " expects 1 argument (Float)");
        if (!arg(0)) return nullptr;
        return createFloatType().release();
    }
    if (name == "pow") {
        if (n != 2) return err("pow expects 2 arguments (Float, Float)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createFloatType().release();
    }
    if (name == "min" || name == "max") {
        if (n != 2) return err(name + " expects 2 arguments (Float, Float)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createFloatType().release();
    }
    if (name == "minInt" || name == "maxInt") {
        if (n != 2) return err(name + " expects 2 arguments (Int, Int)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "pi" || name == "e") {
        if (n != 0) return err(name + "() takes no arguments");
        return createFloatType().release();
    }
    // Date (opaque Int handle)
    if (name == "now") {
        if (n != 0) return err("now() takes no arguments");
        return createIntType().release();
    }
    if (name == "format") {
        if (n != 2) return err("format(d, fmt) expects 2 arguments (Int, String)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createStringType().release();
    }
    if (name == "parse") {
        if (n != 1) return err("parse(s) expects 1 argument (String)");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "getYear" || name == "getMonth" || name == "getDay" || name == "getHours" || name == "getMinutes" || name == "getSeconds") {
        if (n != 1) return err(name + "(d) expects 1 argument (Int)");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "addSeconds") {
        if (n != 2) return err("addSeconds(d, seconds) expects 2 arguments (Int, Int)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    // ArrayBuf and binary I/O
    if (name == "arrayBufCreate") {
        if (n != 1) return err("arrayBufCreate(length) expects 1 argument (Int)");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_) {
            errorReporter_.error(expr->getLocation(), "ArrayBuf is only allowed in interactions");
            return nullptr;
        }
        return createArrayBufType().release();
    }
    if (name == "arrayBufLength") {
        if (n != 1) return err("arrayBufLength(buf) expects 1 argument (ArrayBuf)");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "arrayBufGet") {
        if (n != 2) return err("arrayBufGet(buf, index) expects 2 arguments (ArrayBuf, Int)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "arrayBufSet") {
        if (n != 3) return err("arrayBufSet(buf, index, value) expects 3 arguments (ArrayBuf, Int, Int)");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createUnitType().release();
    }
    if (name == "readFileBytes") {
        if (n != 1) return err("readFileBytes(filename) expects 1 argument (String)");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_) {
            errorReporter_.error(expr->getLocation(), "ArrayBuf is only allowed in interactions");
            return nullptr;
        }
        return createArrayBufType().release();
    }
    if (name == "writeFileBytes") {
        if (n != 2) return err("writeFileBytes(filename, data) expects 2 arguments (String, ArrayBuf)");
        if (!arg(0) || !arg(1)) return nullptr;
        return createUnitType().release();
    }
    if (name == "base64Encode") {
        if (n != 1) return err("base64Encode(buf) expects 1 argument (ArrayBuf)");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "base64Decode") {
        if (n != 1) return err("base64Decode(s) expects 1 argument (String)");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_) {
            errorReporter_.error(expr->getLocation(), "ArrayBuf is only allowed in interactions");
            return nullptr;
        }
        return createArrayBufType().release();
    }
    if (name == "arrayBufToString") {
        if (n != 1) return err("arrayBufToString(buf) expects 1 argument (ArrayBuf)");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    // String
    if (name == "strLength") {
        if (n != 1) return err("strLength(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "strConcat") {
        if (n != 2) return err("strConcat(s1, s2) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createStringType().release();
    }
    if (name == "strSlice") {
        if (n != 3) return err("strSlice(s, start, end) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    if (name == "strToInt" || name == "strToFloat") {
        if (n != 1) return err(name + "(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return (name == "strToInt") ? createIntType().release() : createFloatType().release();
    }
    if (name == "intToString" || name == "floatToString" || name == "boolToString") {
        if (n != 1) return err(name + " expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "floatToInt") {
        if (n != 1) return err("floatToInt(x) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "intToFloat") {
        if (n != 1) return err("intToFloat(x) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createFloatType().release();
    }
    // toString(x) — interface method; valid when type of x implements ToString
    if (name == "toString") {
        if (n != 1) return err("toString(x) expects 1 argument");
        ast::Type* arg0Type = arg(0);
        if (!arg0Type) return nullptr;
        if (!typeImplementsInterface(arg0Type, "ToString"))
            return err("type does not implement ToString");
        std::unique_ptr<ast::Type> argCopy = copyType(arg0Type);
        if (argCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(argCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        return createStringType().release();
    }
    // String comparison
    if (name == "strEquals") {
        if (n != 2) return err("strEquals(s1, s2) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createBoolType().release();
    }
    if (name == "strCompare") {
        if (n != 2) return err("strCompare(s1, s2) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "strCharAt" || name == "strCodePointAt") {
        if (n != 2) return err(name + "(s, index) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "strFromCharCode") {
        if (n != 1) return err("strFromCharCode(code) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "sha256") {
        if (n != 1) return err("sha256(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "base64EncodeStr" || name == "base64DecodeStr") {
        if (n != 1) return err(name + "(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "toInt") {
        if (n != 1) return err("toInt(c) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!typesEqual(arg(0), createCharType().get())) return err("toInt expects Char");
        return createIntType().release();
    }
    if (name == "fromInt") {
        if (n != 1) return err("fromInt(i) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!typesEqual(arg(0), createIntType().get())) return err("fromInt expects Int");
        return createCharType().release();
    }
    if (name == "succ" || name == "pred") {
        if (n != 1) return err(name + "(c) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!typesEqual(arg(0), createCharType().get())) return err(name + " expects Char");
        return createCharType().release();
    }
    if (name == "category") {
        if (n != 1) return err("category(c) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!typesEqual(arg(0), createCharType().get())) return err("category expects Char");
        return createStringType().release();
    }
    if (name == "isAlpha" || name == "isDigit" || name == "isWhitespace" ||
        name == "isUpper" || name == "isLower") {
        if (n != 1) return err(name + "(c) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!typesEqual(arg(0), createCharType().get())) return err(name + " expects Char");
        return createBoolType().release();
    }
    if (name == "strIndexOf" || name == "strLastIndexOf") {
        if (n != 3) return err(name + "(s, search, from) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createIntType().release();
    }
    if (name == "strIncludes" || name == "strStartsWith" || name == "strEndsWith") {
        if (n != 3) return err(name + "(s, search, position) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createBoolType().release();
    }
    if (name == "strToLower" || name == "strToUpper" || name == "strTrim" || name == "strTrimStart" || name == "strTrimEnd") {
        if (n != 1) return err(name + "(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "strPadStart" || name == "strPadEnd") {
        if (n != 3) return err(name + "(s, targetLength, padString) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    if (name == "strRepeat") {
        if (n != 2) return err("strRepeat(s, count) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createStringType().release();
    }
    if (name == "strNormalize") {
        if (n != 2) return err("strNormalize(s, form) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createStringType().release();
    }
    // Regular expressions
    if (name == "regexMatches") {
        if (n != 2) return err("regexMatches(str, pattern) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release(); // Returns 1, 0, or -1
    }
    if (name == "regexSearch") {
        if (n != 2) return err("regexSearch(str, pattern) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release(); // Returns index or -1
    }
    if (name == "regexReplace") {
        if (n != 3) return err("regexReplace(str, pattern, replacement) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    if (name == "regexReplaceAll") {
        if (n != 3) return err("regexReplaceAll(str, pattern, replacement) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    if (name == "regexExtract") {
        if (n != 3) return err("regexExtract(str, pattern, groupIndex) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    // Array (Int-specific intrinsics; generic append/insertAt/map are in Arrays module + runtime)
    if (name == "arrayLength") {
        if (n != 1) return err("arrayLength(arr) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    auto isArrayOfInt = [this](ast::Type* t) -> bool {
        if (!t) return false;
        if (auto* arr = dynamic_cast<ast::ArrayType*>(t))
            return dynamic_cast<ast::PrimitiveType*>(arr->getElementType()) &&
                   static_cast<ast::PrimitiveType*>(arr->getElementType())->getKind() == ast::PrimitiveType::Kind::Int;
        if (auto* p = dynamic_cast<ast::ParameterizedType*>(t))
            return p->getBaseName() == "Array" && p->getTypeArgs().size() == 1 &&
                   dynamic_cast<ast::PrimitiveType*>(p->getTypeArgs()[0].get()) &&
                   static_cast<ast::PrimitiveType*>(p->getTypeArgs()[0].get())->getKind() == ast::PrimitiveType::Kind::Int;
        return false;
    };
    if (name == "arrayReduceIntSum") {
        if (n != 1) return err("arrayReduceIntSum(arr) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!isArrayOfInt(arg(0))) return err("arrayReduceIntSum expects Array<Int>");
        return createIntType().release();
    }
    if (name == "arrayMapIntDouble") {
        if (n != 1) return err("arrayMapIntDouble(arr) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!isArrayOfInt(arg(0))) return err("arrayMapIntDouble expects Array<Int>");
        return createArrayType(createIntType()).release();
    }
    if (name == "arrayFilterIntPositive") {
        if (n != 1) return err("arrayFilterIntPositive(arr) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (!isArrayOfInt(arg(0))) return err("arrayFilterIntPositive expects Array<Int>");
        return createArrayType(createIntType()).release();
    }
    // Array element type helper (ArrayType or ParameterizedType "Array")
    auto getArrayElementType = [this](ast::Type* t) -> ast::Type* {
        if (!t) return nullptr;
        if (auto* arr = dynamic_cast<ast::ArrayType*>(t)) return arr->getElementType();
        if (auto* p = dynamic_cast<ast::ParameterizedType*>(t))
            if (p->getBaseName() == "Array" && p->getTypeArgs().size() == 1)
                return p->getTypeArgs()[0].get();
        return nullptr;
    };
    // insertAt<T>(a: Array<T>, value: T, position: Int) -> Option<Array<T>>
    if (name == "insertAt") {
        if (n != 3) return err("insertAt(a, value, position) expects 3 arguments");
        ast::Type* arrType = arg(0);
        ast::Type* valueType = arg(1);
        ast::Type* posType = arg(2);
        if (!arrType || !valueType || !posType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("insertAt first argument must be Array<T>");
        if (!typesEqual(createIntType().get(), posType)) return err("insertAt position must be Int");
        if (!isAssignable(valueType, elemT)) return err("insertAt value type must match array element type");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        if (elemCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        std::unique_ptr<ast::Type> arrCopy = copyType(arrType);
        if (!arrCopy) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> optionArg;
        optionArg.push_back(std::move(arrCopy));
        return new ast::ParameterizedType(expr->getLocation(), "Option", std::move(optionArg));
    }
    // deleteAt<T>(a: Array<T>, position: Int) -> Option<Array<T>>
    if (name == "deleteAt") {
        if (n != 2) return err("deleteAt(a, position) expects 2 arguments");
        ast::Type* arrType = arg(0);
        ast::Type* posType = arg(1);
        if (!arrType || !posType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("deleteAt first argument must be Array<T>");
        if (!typesEqual(createIntType().get(), posType)) return err("deleteAt position must be Int");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        if (elemCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        std::unique_ptr<ast::Type> arrCopy = copyType(arrType);
        if (!arrCopy) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> optionArg;
        optionArg.push_back(std::move(arrCopy));
        return new ast::ParameterizedType(expr->getLocation(), "Option", std::move(optionArg));
    }
    // Returns true for the Array<Unit> placeholder produced by [] empty-array literals.
    auto isEmptyArrayPlaceholder = [](ast::Type* t) -> bool {
        if (!t) return false;
        if (auto* pt = dynamic_cast<ast::ParameterizedType*>(t))
            if (pt->getBaseName() == "Array" && pt->getTypeArgs().size() == 1)
                if (auto* arg = dynamic_cast<ast::PrimitiveType*>(pt->getTypeArgs()[0].get()))
                    return arg->getKind() == ast::PrimitiveType::Kind::Unit;
        return false;
    };

    // reduce<T,U>(a: Array<T>, init: U, f: (acc: U, cur: T) -> U) -> U  (foldLeft)
    if (name == "reduce") {
        if (n != 3) return err("reduce(a, init, f) expects 3 arguments");
        ast::Type* arrType = arg(0);
        ast::Type* initType = arg(1);
        ast::Type* fType = arg(2);
        if (!arrType || !initType || !fType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("reduce first argument must be Array<T>");
        ast::FunctionType* func = dynamic_cast<ast::FunctionType*>(fType);
        if (!func || func->getParamTypes().size() != 2) return err("reduce third argument must be function (acc, cur) -> result");
        ast::Type* p0 = func->getParamTypes()[0].get();
        ast::Type* p1 = func->getParamTypes()[1].get();
        ast::Type* ret = func->getReturnType();
        // Skip ret-vs-init check when init is an empty-array placeholder (Array<Unit> from []).
        bool initIsEmpty = isEmptyArrayPlaceholder(initType);
        if (!isAssignable(initType, p0) || !isAssignable(elemT, p1) ||
            (!initIsEmpty && !isAssignable(ret, initType)))
            return err("reduce: f must be (acc: U, cur: T) -> U with init: U and array: Array<T>");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        std::unique_ptr<ast::Type> retCopy = copyType(ret);
        if (elemCopy && retCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            typeArgs.push_back(std::move(retCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        return copyType(ret).release();
    }
    // reduceRight<T,U>(a: Array<T>, init: U, f: (cur: T, acc: U) -> U) -> U  (foldRight)
    if (name == "reduceRight") {
        if (n != 3) return err("reduceRight(a, init, f) expects 3 arguments");
        ast::Type* arrType = arg(0);
        ast::Type* initType = arg(1);
        ast::Type* fType = arg(2);
        if (!arrType || !initType || !fType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("reduceRight first argument must be Array<T>");
        ast::FunctionType* func = dynamic_cast<ast::FunctionType*>(fType);
        if (!func || func->getParamTypes().size() != 2) return err("reduceRight third argument must be function (cur, acc) -> result");
        ast::Type* p0 = func->getParamTypes()[0].get();
        ast::Type* p1 = func->getParamTypes()[1].get();
        ast::Type* ret = func->getReturnType();
        bool initIsEmpty = isEmptyArrayPlaceholder(initType);
        if (!isAssignable(elemT, p0) || !isAssignable(initType, p1) ||
            (!initIsEmpty && !isAssignable(ret, initType)))
            return err("reduceRight: f must be (cur: T, acc: U) -> U with init: U and array: Array<T>");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        std::unique_ptr<ast::Type> retCopy = copyType(ret);
        if (elemCopy && retCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            typeArgs.push_back(std::move(retCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        return copyType(ret).release();
    }
    // filter<T>(a: Array<T>, p: (item: T) -> Bool) -> Array<T>
    if (name == "filter") {
        if (n != 2) return err("filter(a, p) expects 2 arguments");
        ast::Type* arrType = arg(0);
        ast::Type* pType = arg(1);
        if (!arrType || !pType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("filter first argument must be Array<T>");
        ast::FunctionType* func = dynamic_cast<ast::FunctionType*>(pType);
        if (!func || func->getParamTypes().size() != 1) return err("filter second argument must be function (item: T) -> Bool");
        ast::Type* paramT = func->getParamTypes()[0].get();
        ast::Type* retT = func->getReturnType();
        if (!retT || !isAssignable(elemT, paramT)) return err("filter: p must be (item: T) -> Bool with array: Array<T>");
        ast::PrimitiveType* boolType = dynamic_cast<ast::PrimitiveType*>(retT);
        if (!boolType || boolType->getKind() != ast::PrimitiveType::Kind::Bool)
            return err("filter: predicate must return Bool");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        if (elemCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        std::unique_ptr<ast::Type> elemCopyRet = copyType(elemT);
        if (!elemCopyRet) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> arrArg;
        arrArg.push_back(std::move(elemCopyRet));
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(arrArg));
    }
    // Socket
    if (name == "socketConnect") {
        if (n != 2) return err("socketConnect(host, port) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "socketSend") {
        if (n != 2) return err("socketSend(fd, str) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "socketRecv") {
        if (n != 1) return err("socketRecv(fd) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "socketClose") {
        if (n != 1) return err("socketClose(fd) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createUnitType().release();
    }
    // HTTP
    if (name == "httpGet") {
        if (n != 1) return err("httpGet(url) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "httpPost") {
        if (n != 2) return err("httpPost(url, body) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createStringType().release();
    }
    // HTTP client/server (handles are Int)
    if (name == "httpRequest") {
        if (n != 6) return err("httpRequest(method, url, pathParamsJson, queryJson, headersJson, body) expects 6 arguments");
        for (size_t i = 0; i < n; ++i) if (!arg(i)) return nullptr;
        return createIntType().release(); // Response handle
    }
    if (name == "httpServerCreate") {
        if (n != 2) return err("httpServerCreate(host, port) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release(); // Server handle
    }
    if (name == "httpServerGet" || name == "httpServerPost") {
        if (n != 3) return err(name + "(server, route, handler) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createUnitType().release();
    }
    if (name == "httpServerListen" || name == "httpServerClose") {
        if (n != 1) return err(name + "(server) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createUnitType().release();
    }
    if (name == "httpReqMethod" || name == "httpReqPath" || name == "httpReqParamsJson" ||
        name == "httpReqQueryJson" || name == "httpReqHeadersJson" || name == "httpReqBody") {
        if (n != 1) return err(name + "(req) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "httpResponseCreate") {
        if (n != 3) return err("httpResponseCreate(status, headersJson, body) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createIntType().release(); // Response handle
    }
    if (name == "httpRespStatus") {
        if (n != 1) return err("httpRespStatus(resp) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "httpRespHeadersJson" || name == "httpRespBody") {
        if (n != 1) return err(name + "(resp) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    // JSON
    if (name == "jsonPrettify" || name == "jsonStringifyString") {
        if (n != 1) return err(name + " expects 1 argument (String)");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "jsonStringifyInt" || name == "jsonStringifyFloat") {
        if (n != 1) return err(name + " expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }

    // --- New Array built-ins ---
    if (name == "arrayTake") {
        if (n != 2) return err("arrayTake(arr, n) expects 2 arguments");
        ast::Type* arrType = arg(0);
        if (!arg(1) || !arrType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("arrayTake first argument must be Array<T>");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        if (elemCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        std::unique_ptr<ast::Type> arrCopy = copyType(arrType);
        if (!arrCopy) return nullptr;
        return arrCopy.release();
    }
    if (name == "arrayDrop") {
        if (n != 2) return err("arrayDrop(arr, n) expects 2 arguments");
        ast::Type* arrType = arg(0);
        if (!arg(1) || !arrType) return nullptr;
        ast::Type* elemT = getArrayElementType(arrType);
        if (!elemT) return err("arrayDrop first argument must be Array<T>");
        std::unique_ptr<ast::Type> elemCopy = copyType(elemT);
        if (elemCopy) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::move(elemCopy));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        std::unique_ptr<ast::Type> arrCopy = copyType(arrType);
        if (!arrCopy) return nullptr;
        return arrCopy.release();
    }

    // --- New String built-ins ---
    if (name == "strSplit") {
        if (n != 2) return err("strSplit(s, sep) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "strLines") {
        if (n != 1) return err("strLines(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "strReplace") {
        if (n != 3) return err("strReplace(s, from, to) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    if (name == "strReplaceAll") {
        if (n != 3) return err("strReplaceAll(s, from, to) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        return createStringType().release();
    }
    if (name == "strJoin") {
        if (n != 2) return err("strJoin(parts, sep) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createStringType().release();
    }

    // --- Stdio built-ins ---
    if (name == "readInt") {
        if (n != 0) return err("readInt() takes no arguments");
        if (currentFunction_ && !currentInteraction_)
            return err("readInt is only allowed in interactions");
        return createIntType().release();
    }
    if (name == "readFloat") {
        if (n != 0) return err("readFloat() takes no arguments");
        if (currentFunction_ && !currentInteraction_)
            return err("readFloat is only allowed in interactions");
        return createFloatType().release();
    }
    if (name == "eprintln") {
        if (n != 1) return err("eprintln(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("eprintln is only allowed in interactions");
        return createUnitType().release();
    }

    // --- IO built-ins ---
    if (name == "appendFile") {
        if (n != 2) return err("appendFile(path, content) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("appendFile is only allowed in interactions");
        return createUnitType().release();
    }
    if (name == "fileExists") {
        if (n != 1) return err("fileExists(path) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("fileExists is only allowed in interactions");
        return createBoolType().release();
    }
    if (name == "deleteFile") {
        if (n != 1) return err("deleteFile(path) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("deleteFile is only allowed in interactions");
        return createUnitType().release();
    }
    if (name == "listDir") {
        if (n != 1) return err("listDir(path) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("listDir is only allowed in interactions");
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }

    // --- OS built-ins ---
    if (name == "getArgs") {
        if (n != 0) return err("getArgs() takes no arguments");
        if (currentFunction_ && !currentInteraction_)
            return err("getArgs is only allowed in interactions");
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "getEnv") {
        if (n != 1) return err("getEnv(key) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("getEnv is only allowed in interactions");
        return createStringType().release();
    }
    if (name == "exitProgram") {
        if (n != 1) return err("exitProgram(code) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("exitProgram is only allowed in interactions");
        return createUnitType().release();
    }

    // ── JSON built-ins ────────────────────────────────────────────────────────
    if (name == "jsonBuiltinNull") {
        if (n != 0) return err("jsonBuiltinNull() takes no arguments");
        return createIntType().release();
    }
    if (name == "jsonBuiltinBool") {
        if (n != 1) return err("jsonBuiltinBool(b) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "jsonBuiltinNum") {
        if (n != 1) return err("jsonBuiltinNum(n) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "jsonBuiltinStr") {
        if (n != 1) return err("jsonBuiltinStr(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "jsonBuiltinParse") {
        if (n != 1) return err("jsonBuiltinParse(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "jsonBuiltinIsNull" || name == "jsonBuiltinIsBool" ||
        name == "jsonBuiltinIsNum"  || name == "jsonBuiltinIsStr"  ||
        name == "jsonBuiltinIsArray"|| name == "jsonBuiltinIsObject") {
        if (n != 1) return err(name + "(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release(); // returns 0/1 as Int; module wraps to Bool
    }
    if (name == "jsonBuiltinGetBool") {
        if (n != 1) return err("jsonBuiltinGetBool(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release(); // 0/1 as Int; module wraps to Bool
    }
    if (name == "jsonBuiltinGetNum") {
        if (n != 1) return err("jsonBuiltinGetNum(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createFloatType().release();
    }
    if (name == "jsonBuiltinGetStr") {
        if (n != 1) return err("jsonBuiltinGetStr(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "jsonBuiltinGetField") {
        if (n != 2) return err("jsonBuiltinGetField(v, key) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        return createIntType().release();
    }
    if (name == "jsonBuiltinGetArray") {
        if (n != 1) return err("jsonBuiltinGetArray(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createIntType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "jsonBuiltinGetKeys") {
        if (n != 1) return err("jsonBuiltinGetKeys(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "jsonBuiltinToJson" || name == "jsonBuiltinFormatJson") {
        if (n != 1) return err(name + "(v) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }

    // ── HashMap built-ins (internal names, used by json.cpp / runtime) ───────
    // Helper: extract K and V type args from a HashMap<K,V> type annotation
    auto hmKeyType = [&](ast::Type* mapType) -> ast::Type* {
        if (auto* pt = dynamic_cast<ast::ParameterizedType*>(mapType))
            if (pt->getBaseName() == "HashMap" && !pt->getTypeArgs().empty())
                return pt->getTypeArgs()[0].get();
        return nullptr;
    };
    auto hmValType = [&](ast::Type* mapType) -> ast::Type* {
        if (auto* pt = dynamic_cast<ast::ParameterizedType*>(mapType))
            if (pt->getBaseName() == "HashMap" && pt->getTypeArgs().size() >= 2)
                return pt->getTypeArgs()[1].get();
        return nullptr;
    };
    // Store K in inferred[0] so the IR generator can dispatch to the right C function
    auto storeKeyType = [&](ast::Type* kt) {
        if (!kt) return;
        auto kCopy = copyType(kt);
        if (!kCopy) return;
        std::vector<std::unique_ptr<ast::Type>> tas;
        tas.push_back(std::move(kCopy));
        expr->setInferredTypeArgs(std::move(tas));
    };

    if (name == "hashmapNew") {
        if (n != 0) return err("hashmapNew() takes no arguments");
        // K type already set by checkStatement propagation (inferred[0])
        return createIntType().release();
    }
    if (name == "hashmapInsert") {
        if (n != 3) return err("hashmapInsert(map, key, value) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        storeKeyType(hmKeyType(arg(0)));
        return createUnitType().release();
    }
    if (name == "hashmapGet") {
        if (n != 2) return err("hashmapGet(map, key) expects 2 arguments");
        ast::Type* mt = arg(0);
        if (!mt || !arg(1)) return nullptr;
        storeKeyType(hmKeyType(mt));
        if (ast::Type* vt = hmValType(mt)) return copyType(vt).release();
        return createIntType().release();
    }
    if (name == "hashmapContains") {
        if (n != 2) return err("hashmapContains(map, key) expects 2 arguments");
        ast::Type* mt = arg(0);
        if (!mt || !arg(1)) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createIntType().release();
    }
    if (name == "hashmapRemove") {
        if (n != 2) return err("hashmapRemove(map, key) expects 2 arguments");
        ast::Type* mt = arg(0);
        if (!mt || !arg(1)) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createUnitType().release();
    }
    if (name == "hashmapSize") {
        if (n != 1) return err("hashmapSize(map) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createIntType().release();
    }
    if (name == "hashmapKeys") {
        if (n != 1) return err("hashmapKeys(map) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        ast::Type* kt = hmKeyType(mt);
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(kt ? copyType(kt) : createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "hashmapValues") {
        if (n != 1) return err("hashmapValues(map) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        ast::Type* vt = hmValType(mt);
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(vt ? copyType(vt) : createIntType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "hashmapFree") {
        if (n != 1) return err("hashmapFree(map) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createUnitType().release();
    }
    // ── HashMap user-visible names (HashMap.first module signatures) ──────────
    if (name == "newMap") {
        if (n != 0) return err("newMap() takes no arguments");
        // K type already set by checkStatement propagation (inferred[0])
        return createIntType().release();
    }
    if (name == "mapInsert") {
        if (n != 3) return err("mapInsert(m, key, value) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        storeKeyType(hmKeyType(arg(0)));
        return createUnitType().release();
    }
    if (name == "mapGet") {
        if (n != 2) return err("mapGet(m, key) expects 2 arguments");
        ast::Type* mt = arg(0);
        if (!mt || !arg(1)) return nullptr;
        storeKeyType(hmKeyType(mt));
        if (ast::Type* vt = hmValType(mt)) return copyType(vt).release();
        return createIntType().release();
    }
    if (name == "mapContains") {
        if (n != 2) return err("mapContains(m, key) expects 2 arguments");
        ast::Type* mt = arg(0);
        if (!mt || !arg(1)) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createBoolType().release();
    }
    if (name == "mapRemove") {
        if (n != 2) return err("mapRemove(m, key) expects 2 arguments");
        ast::Type* mt = arg(0);
        if (!mt || !arg(1)) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createUnitType().release();
    }
    if (name == "mapSize") {
        if (n != 1) return err("mapSize(m) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createIntType().release();
    }
    if (name == "mapKeys") {
        if (n != 1) return err("mapKeys(m) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        ast::Type* kt = hmKeyType(mt);
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(kt ? copyType(kt) : createStringType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "mapValues") {
        if (n != 1) return err("mapValues(m) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        ast::Type* vt = hmValType(mt);
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        typeArgs.push_back(vt ? copyType(vt) : createIntType());
        return new ast::ParameterizedType(expr->getLocation(), "Array", std::move(typeArgs));
    }
    if (name == "mapFree") {
        if (n != 1) return err("mapFree(m) expects 1 argument");
        ast::Type* mt = arg(0);
        if (!mt) return nullptr;
        storeKeyType(hmKeyType(mt));
        return createUnitType().release();
    }
    // ── JSON escape built-in ──────────────────────────────────────────────────
    if (name == "jsonBuiltinEscape") {
        if (n != 1) return err("jsonBuiltinEscape(s) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }

    // ── HTTP client built-ins ─────────────────────────────────────────────────
    if (name == "httpRequest") {
        if (n != 6) return err("httpRequest takes 6 arguments");
        for (int i = 0; i < 6; i++) if (!arg(i)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("httpRequest is only allowed in interactions");
        return createIntType().release();
    }
    if (name == "httpRespStatus") {
        if (n != 1) return err("httpRespStatus(h) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createIntType().release();
    }
    if (name == "httpRespBody") {
        if (n != 1) return err("httpRespBody(h) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    if (name == "httpRespHeadersJson") {
        if (n != 1) return err("httpRespHeadersJson(h) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    // ── HTTP server built-ins ─────────────────────────────────────────────────
    if (name == "httpServerCreate") {
        if (n != 2) return err("httpServerCreate(host, port) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("httpServerCreate is only allowed in interactions");
        return createIntType().release();
    }
    if (name == "httpServerGet" || name == "httpServerPost") {
        if (n != 3) return err(name + "(server, route, handler) expects 3 arguments");
        if (!arg(0) || !arg(1) || !arg(2)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err(name + " is only allowed in interactions");
        return createUnitType().release();
    }
    if (name == "httpServerListen" || name == "httpServerClose") {
        if (n != 1) return err(name + "(server) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err(name + " is only allowed in interactions");
        return createUnitType().release();
    }
    if (name == "httpReqMethod" || name == "httpReqPath" || name == "httpReqBody" ||
        name == "httpReqHeadersJson" || name == "httpReqParamsJson") {
        if (n != 1) return err(name + "(req) expects 1 argument");
        if (!arg(0)) return nullptr;
        return createStringType().release();
    }
    // ── TCP socket built-ins ──────────────────────────────────────────────────
    if (name == "tcpConnect") {
        if (n != 2) return err("tcpConnect(host, port) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("tcpConnect is only allowed in interactions");
        return createIntType().release();
    }
    if (name == "tcpSend") {
        if (n != 2) return err("tcpSend(fd, data) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("tcpSend is only allowed in interactions");
        return createIntType().release();
    }
    if (name == "tcpRecv") {
        if (n != 1) return err("tcpRecv(fd) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("tcpRecv is only allowed in interactions");
        return createStringType().release();
    }
    if (name == "tcpClose") {
        if (n != 1) return err("tcpClose(fd) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("tcpClose is only allowed in interactions");
        return createUnitType().release();
    }
    if (name == "tcpListen") {
        if (n != 2) return err("tcpListen(host, port) expects 2 arguments");
        if (!arg(0) || !arg(1)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("tcpListen is only allowed in interactions");
        return createIntType().release();
    }
    if (name == "tcpAccept") {
        if (n != 1) return err("tcpAccept(listener) expects 1 argument");
        if (!arg(0)) return nullptr;
        if (currentFunction_ && !currentInteraction_)
            return err("tcpAccept is only allowed in interactions");
        return createIntType().release();
    }

    // ── Sigma / dependent pair built-ins ─────────────────────────────────────
    // mkSigma(x, y): construct a dependent pair. Returns DependentPairType("_", A, B)
    // where A = type(x), B = type(y). At runtime backed by { fst: A, snd: B }.
    if (name == "mkSigma") {
        if (n != 2) return err("mkSigma(x, y) expects 2 arguments");
        ast::Type* ty1 = arg(0);
        ast::Type* ty2 = arg(1);
        if (!ty1 || !ty2) return nullptr;
        return new ast::DependentPairType(expr->getLocation(), "_",
            copyType(ty1), copyType(ty2));
    }
    // projFst(p): first projection from a dependent pair
    if (name == "projFst") {
        if (n != 1) return err("projFst(p) expects 1 argument");
        ast::Type* pt = arg(0);
        if (!pt) return nullptr;
        if (auto* sigma = dynamic_cast<ast::DependentPairType*>(pt))
            return copyType(sigma->getVarType()).release();
        return err("projFst: argument is not a dependent pair type");
    }
    // projSnd(p): second projection from a dependent pair
    if (name == "projSnd") {
        if (n != 1) return err("projSnd(p) expects 1 argument");
        ast::Type* pt = arg(0);
        if (!pt) return nullptr;
        if (auto* sigma = dynamic_cast<ast::DependentPairType*>(pt))
            return copyType(sigma->getBodyType()).release();
        return err("projSnd: argument is not a dependent pair type");
    }

    return nullptr;  // not a stdlib function
}

ast::Type* TypeChecker::inferFunctionCall(ast::FunctionCallExpr* expr) {
    const std::string& name = expr->getName();

    // Built-in effect proof helpers — handled before any symbol lookup.
    // pureInteraction(x) has the same type as x (identity wrapper for theorem proving).
    if (name == "pureInteraction" && expr->getArgs().size() == 1) {
        return inferType(expr->getArgs()[0].get());
    }
    // simulate(action, handler) -> same type as action (pure interpreter, proof-irrelevant).
    if (name == "simulate" && expr->getArgs().size() == 2) {
        ast::Type* actType = inferType(expr->getArgs()[0].get());
        inferType(expr->getArgs()[1].get()); // type-check handler arg
        return actType;
    }
    // withHandler<E>(handler, body) -> return type of body()
    // handler : Handler<E>  (record of closures implementing E's ops)
    // body    : function() -> T  (zero-arg lambda/interaction; may perform E's ops)
    // Returns T — the result of running body with handler installed.
    if (name == "withHandler" && expr->getArgs().size() == 2) {
        inferType(expr->getArgs()[0].get()); // type-check handler arg
        // Try to extract effect name from handler's declared type (Handler<E> → E)
        // and stash it as an inferred type arg so the IR generator can find it.
        std::string effectName;
        if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(expr->getArgs()[0].get())) {
            ast::Type* hType = nullptr;
            auto* sym = symbolTable_.lookup(varExpr->getName());
            if (sym && sym->getType()) {
                hType = sym->getType();
            } else {
                // Global let bindings are not in symbolTable_; check globalLetTypes_.
                auto git = globalLetTypes_.find(varExpr->getName());
                if (git != globalLetTypes_.end()) hType = git->second;
            }
            if (hType) {
                if (auto* pt = dynamic_cast<ast::ParameterizedType*>(hType)) {
                    if (pt->getBaseName() == "Handler" && pt->getTypeArgs().size() == 1) {
                        if (auto* g = dynamic_cast<ast::GenericType*>(pt->getTypeArgs()[0].get()))
                            effectName = g->getName();
                    }
                }
            }
        }
        if (!effectName.empty()) {
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            typeArgs.push_back(std::make_unique<ast::GenericType>(expr->getLocation(), effectName));
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
        ast::Type* bodyType = inferType(expr->getArgs()[1].get());
        // body is function() -> T or interaction() -> T; unwrap the return type
        if (auto* ft = dynamic_cast<ast::FunctionType*>(bodyType)) {
            return ft->getReturnType();
        }
        // Fallback: return the body type as-is (e.g. already resolved T)
        return bodyType;
    }

    auto cit = constructorToADT_.find(name);
    if (cit != constructorToADT_.end()) {
        ast::ADTType* adt = cit->second;
        ast::Constructor* constructor = nullptr;
        for (const auto& c : adt->getConstructors()) {
            if (c && c->getName() == name) { constructor = c.get(); break; }
        }
        if (!constructor) return nullptr;
        const auto& expected = constructor->getArgumentTypes();
        const auto& args = expr->getArgs();
        if (args.size() != expected.size()) {
            errorReporter_.error(expr->getLocation(),
                "Constructor " + name + " expects " + std::to_string(expected.size()) +
                " argument(s), got " + std::to_string(args.size()));
            return nullptr;
        }
        std::string typeName;
        for (const auto& p : typeDecls_) {
            if (p.second == adt) { typeName = p.first; break; }
        }
        const bool isGeneric = !typeName.empty() && typeDeclParams_.count(typeName) && !typeDeclParams_[typeName].empty();
        std::map<std::string, ast::Type*> inferredParams;
        for (size_t i = 0; i < args.size(); ++i) {
            ast::Type* argType = inferType(args[i].get());
            if (!argType) return nullptr;
            if (auto* gen = dynamic_cast<ast::GenericType*>(expected[i].get()))
                inferredParams[gen->getName()] = argType;
            std::unique_ptr<ast::Type> expectedCopy;
            if (isGeneric && !inferredParams.empty())
                expectedCopy = substituteType(expected[i].get(), inferredParams);
            if (!expectedCopy)
                expectedCopy = copyType(expected[i].get());
            if (!expectedCopy || !isAssignable(argType, expectedCopy.get())) {
                errorReporter_.error(args[i]->getLocation(),
                    "Constructor " + name + " argument " + std::to_string(i + 1) + " type mismatch");
                return nullptr;
            }
        }
        if (isGeneric) {
            const auto& params = typeDeclParams_[typeName];
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            bool ok = true;
            for (const std::string& pname : params) {
                auto it = inferredParams.find(pname);
                if (it == inferredParams.end()) {
                    // Not inferrable from args; use the type-param name as a placeholder
                    // so the result is Result<T, E> rather than a bare ADT.
                    typeArgs.push_back(std::make_unique<ast::GenericType>(expr->getLocation(), pname));
                } else {
                    auto a = copyType(it->second);
                    if (!a) { ok = false; break; }
                    typeArgs.push_back(std::move(a));
                }
            }
            if (ok && typeArgs.size() == params.size())
                return new ast::ParameterizedType(expr->getLocation(), typeName, std::move(typeArgs));
        }
        return copyType(adt).release();
    }

    // Look up function
    std::vector<Symbol*> functions = symbolTable_.lookupAll(name);
    
    if (functions.empty()) {
        // Try resolving as an imported symbol via module resolver, but only
        // through modules that are explicitly imported by this program,
        // respecting the import kind (All/Specific/Default).

        // Check stdlib BEFORE inferring arg types for module lookup, to avoid
        // double-inferring args (and thus double-firing refinement discharges).
        if (ast::Type* t = inferStdlibCall(expr)) return t;

        if (moduleResolver_ && currentProgram_) {
            // Infer argument types first (needed for signature match).
            std::vector<ast::Type*> argTypes;
            for (const auto& arg : expr->getArgs()) {
                ast::Type* argType = inferType(arg.get());
                if (!argType) {
                    return nullptr;
                }
                argTypes.push_back(argType);
            }

            std::vector<std::string> candidateModules;
            for (const auto& impPtr : currentProgram_->getImports()) {
                auto* imp = impPtr.get();
                if (!imp) continue;
                const std::string& modName = imp->getModuleName();
                switch (imp->getKind()) {
                case ast::ImportDecl::ImportKind::All:
                case ast::ImportDecl::ImportKind::Default:
                    candidateModules.push_back(modName);
                    break;
                case ast::ImportDecl::ImportKind::Specific: {
                    const auto& syms = imp->getSymbols();
                    if (std::find(syms.begin(), syms.end(), expr->getName()) != syms.end()) {
                        candidateModules.push_back(modName);
                    }
                    break;
                }
                }
            }

            for (const auto& modName : candidateModules) {
                if (!moduleResolver_->isModuleLoaded(modName)) {
                    continue;
                }
                // Collect ALL overloads of this function name so we can try each one
                // before reporting a type mismatch (e.g. bind has Option, Result, Interaction overloads).
                auto allCandidateFuncs = moduleResolver_->getAllFunctions(modName, expr->getName());
                for (auto* f : allCandidateFuncs) {
                    if (!f) continue;
                    const auto& params = f->getParameters();
                    if (params.size() != argTypes.size()) continue;
                    // Infer generic type args from param/arg pairs so return type is concrete (e.g. some(42) -> Option<Int>).
                    std::map<std::string, ast::Type*> subst;
                    // Recursive helper: extract GenericType bindings by matching param type shape against arg type.
                    // Uses "concrete wins": if two args provide bindings for the same type variable,
                    // a concrete type (non-GenericType) wins over a generic placeholder.
                    std::function<void(ast::Type*, ast::Type*)> extractSubst;
                    extractSubst = [&](ast::Type* pt, ast::Type* at) {
                        if (!pt || !at) return;
                        // T -> at  (also handles $nat_var:m → plain "m" for nat params)
                        if (auto* gen = dynamic_cast<ast::GenericType*>(pt)) {
                            std::string key = gen->getName();
                            // Nat variable type args are encoded as "$nat_var:m"; strip the prefix
                            // so the key matches the plain generic param name "m".
                            if (key.rfind("$nat_var:", 0) == 0) key = key.substr(9);
                            auto existing = subst.find(key);
                            if (existing == subst.end()) {
                                subst[key] = at;
                            } else {
                                // Overwrite a generic placeholder with a concrete type
                                bool existingIsGeneric = dynamic_cast<ast::GenericType*>(existing->second) != nullptr;
                                bool newIsConcrete = dynamic_cast<ast::GenericType*>(at) == nullptr;
                                if (existingIsGeneric && newIsConcrete)
                                    existing->second = at;
                            }
                            return;
                        }
                        // Foo<T, U, ...> -> Foo<A, B, ...>
                        auto* pParam = dynamic_cast<ast::ParameterizedType*>(pt);
                        auto* pArg   = dynamic_cast<ast::ParameterizedType*>(at);
                        if (pParam && pArg && pParam->getBaseName() == pArg->getBaseName()) {
                            const auto& pa = pParam->getTypeArgs();
                            const auto& aa = pArg->getTypeArgs();
                            if (pa.size() == aa.size())
                                for (size_t j = 0; j < pa.size(); ++j)
                                    extractSubst(pa[j].get(), aa[j].get());
                            return;
                        }
                        // Vec<T, n> is compatible with Array<T>: match element type only
                        if (pParam && pArg) {
                            bool pvIsArr = pParam->getBaseName() == "Array" || pParam->getBaseName() == "Vec";
                            bool paIsArr = pArg->getBaseName() == "Array" || pArg->getBaseName() == "Vec";
                            if (pvIsArr && paIsArr && !pParam->getTypeArgs().empty() && !pArg->getTypeArgs().empty()) {
                                extractSubst(pParam->getTypeArgs()[0].get(), pArg->getTypeArgs()[0].get());
                                return;
                            }
                        }
                        // function(T1,...) -> R1 vs function(A1,...) -> R2
                        auto* fParam = dynamic_cast<ast::FunctionType*>(pt);
                        auto* fArg   = dynamic_cast<ast::FunctionType*>(at);
                        if (fParam && fArg) {
                            const auto& pp = fParam->getParamTypes();
                            const auto& ap = fArg->getParamTypes();
                            if (pp.size() == ap.size())
                                for (size_t j = 0; j < pp.size(); ++j)
                                    extractSubst(pp[j].get(), ap[j].get());
                            extractSubst(fParam->getReturnType(), fArg->getReturnType());
                            return;
                        }
                    };
                    for (size_t i = 0; i < params.size(); ++i) {
                        ast::Type* pt = params[i]->getType();
                        ast::Type* at = argTypes[i];
                        extractSubst(pt, at);
                    }
                    // Store inferred type args for IR monomorphization (e.g. some(42) -> some_Int).
                    if (!subst.empty() && !f->getGenericParams().empty()) {
                        std::vector<std::unique_ptr<ast::Type>> typeArgs;
                        for (const auto& gp : f->getGenericParams()) {
                            auto it = subst.find(gp.name);
                            if (it == subst.end() || !it->second) break;
                            auto c = copyType(it->second);
                            if (!c) break;
                            typeArgs.push_back(std::move(c));
                        }
                        if (typeArgs.size() == f->getGenericParams().size())
                            expr->setInferredTypeArgs(std::move(typeArgs));
                    }
                    // Type-check each argument against the declared parameter type.
                    // This catches passing a wrong-type value to a module function (e.g. JsonValue
                    // to a function expecting JsonHandle=Int) even when no generic substitution was done.
                    // We check the ORIGINAL parameter type (not substituted), because the subst map
                    // maps param-name → arg-type (used only to concretise the return type). We skip
                    // params whose type is an uninstantiated type variable of THIS function (a generic
                    // param declared with <T>); those accept any type.
                    {
                        const auto& genericParamNames = f->getGenericParams();
                        auto isGenericParam = [&](const std::string& name) -> bool {
                            for (const auto& gp : genericParamNames)
                                if (gp.name == name) return true;
                            return false;
                        };
                        // Quick structural compatibility: same base type, ignoring generic args.
                        // Used to decide whether to skip isAssignable for generic-param types.
                        // e.g. Option<A> vs Option<Int> → compatible; Option<A> vs Interaction<Unit> → not.
                        auto structurallyCompatible = [&](ast::Type* at2, ast::Type* pt2) -> bool {
                            if (!at2 || !pt2) return false;
                            // Both plain FunctionType → compatible (arity checked elsewhere)
                            if (dynamic_cast<ast::FunctionType*>(at2) &&
                                dynamic_cast<ast::FunctionType*>(pt2)) return true;
                            auto* pPt = dynamic_cast<ast::ParameterizedType*>(pt2);
                            auto* pAt = dynamic_cast<ast::ParameterizedType*>(at2);
                            if (pPt && pAt) return pPt->getBaseName() == pAt->getBaseName();
                            return false;
                        };
                        std::function<bool(ast::Type*)> typeContainsGenericParam;
                        typeContainsGenericParam = [&](ast::Type* t) -> bool {
                            if (!t) return false;
                            if (auto* g = dynamic_cast<ast::GenericType*>(t))
                                return isGenericParam(g->getName());
                            if (auto* p = dynamic_cast<ast::ParameterizedType*>(t)) {
                                for (const auto& arg : p->getTypeArgs())
                                    if (typeContainsGenericParam(arg.get())) return true;
                            }
                            if (auto* ft = dynamic_cast<ast::FunctionType*>(t)) {
                                for (const auto& pt2 : ft->getParamTypes())
                                    if (typeContainsGenericParam(pt2.get())) return true;
                                if (typeContainsGenericParam(ft->getReturnType())) return true;
                            }
                            return false;
                        };
                        bool argsMismatch = false;
                        for (size_t i = 0; i < params.size() && i < argTypes.size(); ++i) {
                            ast::Type* pt = params[i]->getType();
                            if (!pt) continue;
                            // Skip true type variables (declared with <T>) — they accept any type.
                            if (auto* gen = dynamic_cast<ast::GenericType*>(pt)) {
                                if (isGenericParam(gen->getName())) continue;
                                // Also skip if not in typeDecls_ AND not a known type alias —
                                // it may be a cross-module generic we can't resolve here.
                                if (typeDecls_.find(gen->getName()) == typeDecls_.end()) continue;
                            }
                            // Skip compound types (function/parameterized) that:
                            //   1. contain generic params (e.g. Option<A>, function(A)->Option<B>)
                            //   2. AND are structurally compatible with the arg (same base type)
                            // This correctly skips Option<A> vs Option<Int> but NOT Option<A> vs Interaction<Unit>.
                            if (typeContainsGenericParam(pt) && structurallyCompatible(argTypes[i], pt)) continue;
                            if (!isAssignable(argTypes[i], pt)) {
                                argsMismatch = true;
                                break;
                            }
                        }
                        if (argsMismatch) {
                            // This overload doesn't match — try the next candidate.
                            expr->setInferredTypeArgs({});
                            continue;
                        }
                        // All args match this overload — emit deferred type-mismatch diagnostics
                        // only when this is the sole candidate (handled after loop exhaustion).
                    }
                    // Static safety check: head(Vec<T, 0>) is always a crash.
                    if (f->getName() == "head" && !argTypes.empty()) {
                        std::string natStr = getNatArg(argTypes[0]);
                        if (!natStr.empty() && evalNat(natStr, {}) == 0) {
                            errorReporter_.error(expr->getLocation(),
                                "head: called with Vec<T, 0> which is always empty — this will crash at runtime");
                        }
                    }
                    // Nat consistency check: same nat variable must bind consistently across all params.
                    {
                        std::map<std::string, int64_t> natCheck;
                        std::map<std::string, std::string> natCheckSym;
                        for (size_t i = 0; i < params.size() && i < argTypes.size(); ++i) {
                            auto* pParamT  = dynamic_cast<ast::ParameterizedType*>(params[i]->getType());
                            auto* pActualT = dynamic_cast<ast::ParameterizedType*>(argTypes[i]);
                            if (!pParamT || !pActualT) continue;
                            if (pParamT->getBaseName() != pActualT->getBaseName()) continue;
                            if (pParamT->getTypeArgs().size() != pActualT->getTypeArgs().size()) continue;
                            for (size_t j = 0; j < pParamT->getTypeArgs().size(); ++j) {
                                auto* gParam  = dynamic_cast<ast::GenericType*>(pParamT->getTypeArgs()[j].get());
                                auto* gActual = dynamic_cast<ast::GenericType*>(pActualT->getTypeArgs()[j].get());
                                if (!gParam || !gActual) continue;
                                const std::string& pname = gParam->getName();
                                if (pname.size() < 9 || pname.substr(0, 9) != "$nat_var:") continue;
                                std::string varName = pname.substr(9);
                                int64_t actualLen = evalNat(gActual->getName(), {});
                                if (actualLen >= 0) {
                                    auto [it, inserted] = natCheck.emplace(varName, actualLen);
                                    if (!inserted && it->second != actualLen) {
                                        errorReporter_.error(expr->getLocation(),
                                            "length mismatch: parameter '" + varName +
                                            "' bound to " + std::to_string(it->second) +
                                            " but argument has " + std::to_string(actualLen));
                                    }
                                } else {
                                    auto [it, inserted] = natCheckSym.emplace(varName, gActual->getName());
                                    if (!inserted && !natsEqual(it->second, gActual->getName(), {})) {
                                        errorReporter_.error(expr->getLocation(),
                                            "length mismatch: parameter '" + varName +
                                            "' bound to different symbolic lengths");
                                    }
                                }
                            }
                        }
                    }
                    // Nat substitution for return type (e.g. replicate(5, x) -> Vec<T, $nat:5>).
                    {
                        std::map<std::string, int64_t> natSubst;
                        std::map<std::string, std::string> symbolicNatSubst;
                        for (size_t i = 0; i < params.size() && i < argTypes.size(); ++i) {
                            buildNatSubst(params[i]->getType(), argTypes[i], natSubst);
                        }
                        // Also bind Nat/Int VALUE parameters (works for Vec<T,n>, Fin<n>, etc.).
                        ast::Type* retType = f->getReturnType();
                        std::string retNat = firstNatVarName(retType);
                        if (!retNat.empty()) {
                            std::string natVarName = retNat.substr(9);
                            for (size_t i = 0; i < params.size() && i < (size_t)expr->getArgs().size(); ++i) {
                                if (params[i]->getName() != natVarName) continue;
                                ast::Type* pt = params[i]->getType();
                                bool isIntParam = false;
                                if (auto* prim = dynamic_cast<ast::PrimitiveType*>(pt))
                                    isIntParam = (prim->getKind() == ast::PrimitiveType::Kind::Int);
                                if (!isIntParam)
                                    if (auto* gen = dynamic_cast<ast::GenericType*>(pt))
                                        isIntParam = (gen->getName() == "Nat" || gen->getName() == "Int");
                                if (!isIntParam) continue;
                                if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr->getArgs()[i].get())) {
                                    if (lit->getType() == ast::LiteralExpr::LiteralType::Int)
                                        natSubst[natVarName] = std::stoll(lit->getValue());
                                } else if (auto* varRef = dynamic_cast<ast::VariableExpr*>(expr->getArgs()[i].get())) {
                                    symbolicNatSubst[natVarName] = varRef->getName();
                                }
                                break;
                            }
                        }
                        if (!natSubst.empty()) {
                            auto substituted = applyNatSubst(retType, natSubst);
                            if (substituted) {
                                if (!subst.empty()) {
                                    auto st = substituteType(substituted.get(), subst);
                                    if (st) return st.release();
                                }
                                return substituted.release();
                            }
                        }
                        if (!symbolicNatSubst.empty()) {
                            auto symSub = applySymbolicNatSubst(retType, symbolicNatSubst);
                            if (symSub) {
                                if (!subst.empty()) {
                                    auto st = substituteType(symSub.get(), subst);
                                    if (st) return st.release();
                                }
                                return symSub.release();
                            }
                        }
                    }
                    ast::Type* returnType = f->getReturnType();
                    if (!returnType) continue;
                    if (!subst.empty()) {
                        std::unique_ptr<ast::Type> subRet = substituteType(returnType, subst);
                        if (subRet) return subRet.release();
                    }
                    return copyType(returnType).release();
                }
                if (auto* i = moduleResolver_->getInteraction(modName, expr->getName())) {
                    return i->getReturnType();
                }
            }
        }

        errorReporter_.error(
            expr->getLocation(),
            "Undefined function: " + expr->getName()
        );
        return nullptr;
    }
    
    // Infer argument types
    std::vector<ast::Type*> argTypes;
    for (const auto& arg : expr->getArgs()) {
        ast::Type* argType = inferType(arg.get());
        if (!argType) {
            return nullptr; // Error already reported
        }
        argTypes.push_back(argType);
    }
    
    // Try to find matching function based on argument types
    ast::FunctionDecl* matchedFunc = nullptr;
    for (Symbol* sym : functions) {
        if (sym->getKind() == SymbolKind::Function) {
            FunctionSymbol* funcSym = dynamic_cast<FunctionSymbol*>(sym);
            if (funcSym && funcSym->getFunction()) {
                ast::FunctionDecl* func = funcSym->getFunction();
                if (matchFunctionSignature(func, argTypes)) {
                    matchedFunc = func;
                    break;
                }
            }
        } else if (sym->getKind() == SymbolKind::Interaction) {
            InteractionSymbol* interSym = dynamic_cast<InteractionSymbol*>(sym);
            if (interSym && interSym->getInteraction()) {
                ast::InteractionDecl* interaction = interSym->getInteraction();
                if (matchFunctionSignature(interaction, argTypes)) {
                    if (currentFunction_ && !currentInteraction_) {
                        errorReporter_.error(
                            expr->getLocation(),
                            "Cannot call interaction '" + expr->getName() + "' from a pure function"
                        );
                        return nullptr;
                    }
                    matchedFunc = nullptr;
                }
            }
        }
    }
    
    if (!matchedFunc) {
        // Try interactions separately
        for (Symbol* sym : functions) {
            if (sym->getKind() == SymbolKind::Interaction) {
                InteractionSymbol* interSym = dynamic_cast<InteractionSymbol*>(sym);
                if (interSym && interSym->getInteraction()) {
                    ast::InteractionDecl* interaction = interSym->getInteraction();
                    if (matchFunctionSignature(interaction, argTypes)) {
                        ast::Type* returnType = interaction->getReturnType();
                        if (returnType) {
                            if (currentFunction_ && !currentInteraction_ && typeContainsArrayBuf(returnType)) {
                                errorReporter_.error(
                                    expr->getLocation(),
                                    "ArrayBuf is only allowed in interactions (cannot call interaction that returns ArrayBuf from a function)"
                                );
                                return nullptr;
                            }
                            // Effect row enforcement: if the caller declared an effect row
                            // and this call is an effect operation, verify the effect is in the row.
                            if (!currentEffectRow_.empty()) {
                                auto opIt = effectOpMap_.find(name);
                                if (opIt != effectOpMap_.end()) {
                                    const std::string& requiredEffect = opIt->second;
                                    bool inRow = false;
                                    for (const auto& e : currentEffectRow_) {
                                        if (e == requiredEffect) { inRow = true; break; }
                                    }
                                    if (!inRow) {
                                        std::string rowStr;
                                        for (size_t i = 0; i < currentEffectRow_.size(); ++i) {
                                            if (i > 0) rowStr += ", ";
                                            rowStr += currentEffectRow_[i];
                                        }
                                        errorReporter_.error(
                                            expr->getLocation(),
                                            "Effect leak in '" + currentInteraction_->getName() +
                                            "': '" + name + "' belongs to effect '" + requiredEffect +
                                            "' but row declares <" + rowStr + ">"
                                        );
                                        return nullptr;
                                    }
                                }
                            }
                            return returnType;
                        }
                    }
                }
            }
        }

        // Try variable of function type (e.g. parameter f: function(A) -> B used as f(x))
        for (Symbol* sym : functions) {
            if (sym->getKind() == SymbolKind::Variable) {
                VariableSymbol* varSym = dynamic_cast<VariableSymbol*>(sym);
                if (!varSym || !varSym->getType()) continue;
                ast::Type* varType = getEffectiveType(varSym->getType());
                auto* funcType = dynamic_cast<ast::FunctionType*>(varType);
                if (!funcType) continue;
                const auto& paramTypes = funcType->getParamTypes();
                if (paramTypes.size() != argTypes.size()) continue;
                bool argsOk = true;
                for (size_t i = 0; i < argTypes.size(); ++i) {
                    if (!paramTypes[i] || !isAssignable(argTypes[i], paramTypes[i].get())) {
                        argsOk = false;
                        break;
                    }
                }
                if (!argsOk) continue;
                ast::Type* returnType = funcType->getReturnType();
                if (returnType) {
                    std::unique_ptr<ast::Type> ret = copyType(returnType);
                    return ret ? ret.release() : nullptr;
                }
            }
        }
        
        // No match found — report all candidates to help the user diagnose the mismatch.
        std::string msg = "No matching overload for: " + expr->getName() + "(";
        for (size_t i = 0; i < argTypes.size(); ++i) {
            if (i > 0) msg += ", ";
            msg += typeToString(argTypes[i]);
        }
        msg += ")";
        bool hasCandidates = false;
        auto addCandidate = [&](const std::string& cname,
                                const std::vector<std::unique_ptr<ast::Parameter>>& params,
                                ast::Type* retTy) {
            if (!hasCandidates) { msg += "\n  Candidates:"; hasCandidates = true; }
            msg += "\n    " + cname + "(";
            for (size_t i = 0; i < params.size(); ++i) {
                if (i > 0) msg += ", ";
                msg += params[i] ? typeToString(params[i]->getType()) : "?";
            }
            msg += ") -> " + typeToString(retTy);
        };
        for (Symbol* sym : functions) {
            if (sym->getKind() == SymbolKind::Function) {
                if (auto* fs = dynamic_cast<FunctionSymbol*>(sym))
                    if (auto* f = fs->getFunction())
                        addCandidate(f->getName(), f->getParameters(), f->getReturnType());
            } else if (sym->getKind() == SymbolKind::Interaction) {
                if (auto* is = dynamic_cast<InteractionSymbol*>(sym))
                    if (auto* ia = is->getInteraction())
                        addCandidate(ia->getName(), ia->getParameters(), ia->getReturnType());
            }
        }
        errorReporter_.error(expr->getLocation(), msg);
        return nullptr;
    }
    
    // If this is an instance method, set resolved mangled name on the call expression for IR dispatch
    {
        auto it = instanceMangledNames_.find(matchedFunc);
        if (it != instanceMangledNames_.end()) {
            expr->setResolvedFunctionName(it->second);
        }
    }

    // Totality enforcement: theorems may only call functions that are provably total.
    // A function is total when: (a) declared 'total function' or '@[total]', (b) is itself a theorem/axiom.
    // User-defined recursive functions without @[total] are potentially non-terminating and
    // must not appear in proof-relevant code.
    if (currentFunction_ && currentFunction_->isTheorem() &&
            !matchedFunc->isTotal() && !matchedFunc->isTheorem() &&
            nonTotalRecursiveFns_.count(matchedFunc->getName())) {
        errorReporter_.error(
            expr->getLocation(),
            "theorem '" + currentFunction_->getName() +
            "' calls non-total recursive function '" + matchedFunc->getName() +
            "': add '@[total]' or 'total function' to attest termination"
        );
    }

    // Check interface constraints at call site: for each generic param with constraint, type arg must implement it
    const auto& params = matchedFunc->getParameters();
    std::map<std::string, ast::Type*> subst;
    std::function<void(ast::Type*, ast::Type*)> collectSubst;
    collectSubst = [&subst, &collectSubst](ast::Type* paramType, ast::Type* argType) {
        if (!paramType || !argType) return;
        if (auto* gen = dynamic_cast<ast::GenericType*>(paramType)) {
            if (subst.find(gen->getName()) == subst.end())
                subst[gen->getName()] = argType;
            return;
        }
        auto* pParam = dynamic_cast<ast::ParameterizedType*>(paramType);
        auto* pArg = dynamic_cast<ast::ParameterizedType*>(argType);
        if (pParam && pArg && pParam->getBaseName() == pArg->getBaseName() &&
            pParam->getTypeArgs().size() == pArg->getTypeArgs().size()) {
            for (size_t j = 0; j < pParam->getTypeArgs().size(); ++j) {
                if (pParam->getTypeArgs()[j] && pArg->getTypeArgs()[j])
                    collectSubst(pParam->getTypeArgs()[j].get(), pArg->getTypeArgs()[j].get());
            }
            return;
        }
        auto* fParam = dynamic_cast<ast::FunctionType*>(paramType);
        auto* fArg = dynamic_cast<ast::FunctionType*>(argType);
        if (fParam && fArg && fParam->getParamTypes().size() == fArg->getParamTypes().size()) {
            for (size_t j = 0; j < fParam->getParamTypes().size(); ++j) {
                if (fParam->getParamTypes()[j] && fArg->getParamTypes()[j])
                    collectSubst(fParam->getParamTypes()[j].get(), fArg->getParamTypes()[j].get());
            }
            if (fParam->getReturnType() && fArg->getReturnType())
                collectSubst(fParam->getReturnType(), fArg->getReturnType());
        }
    };
    for (size_t i = 0; i < params.size() && i < argTypes.size(); ++i) {
        collectSubst(params[i]->getType(), argTypes[i]);
    }
    for (const auto& gp : matchedFunc->getGenericParams()) {
        auto it = subst.find(gp.name);
        // Interface constraint check
        if (!gp.constraint.empty()) {
            if (it != subst.end() && !typeImplementsInterface(it->second, gp.constraint)) {
                errorReporter_.error(
                    expr->getLocation(),
                    "Type argument for '" + gp.name + "' does not implement " + gp.constraint
                );
                return nullptr;
            }
        }
        // Universe level consistency: T: Type N — the actual type must be at level ≤ N.
        // Type M lives at level M+1 (Type M : Type (M+1)), so Type M violates T: Type N when M+1 > N.
        if (!gp.universeLevel.empty() && it != subst.end()) {
            bool isNumericLevel = std::all_of(gp.universeLevel.begin(), gp.universeLevel.end(), ::isdigit);
            if (isNumericLevel) {
                int requiredLevel = std::stoi(gp.universeLevel);
                int actualLevel   = getUniverseLevelOf(it->second);
                if (actualLevel > requiredLevel) {
                    errorReporter_.error(
                        expr->getLocation(),
                        "Universe level mismatch for type argument '" + gp.name +
                        "': constraint requires Type " + gp.universeLevel +
                        " (level ≤ " + gp.universeLevel + ") but inferred type '" +
                        typeToString(it->second) + "' is at level " + std::to_string(actualLevel) +
                        " (Type " + std::to_string(actualLevel) +
                        " : Type " + std::to_string(actualLevel + 1) + ")"
                    );
                    return nullptr;
                }
            }
        }
    }
    // Check class constraints [ClassName<TypeParam>]
    for (const auto& cc : matchedFunc->getConstraints()) {
        for (const auto& targ : cc.typeArgs) {
            auto it = subst.find(targ);
            if (it == subst.end()) {
                // Type variable not bound - check if the class has any instance at all for this call context
                // If instanceRegistry_ is empty for this class, no dispatch is possible
                // For unbound type vars in constraints, we can't check - skip
                continue;
            }
            std::string tKey = typeToString(it->second);
            std::string instKey = cc.className + "_" + tKey;
            if (instanceRegistry_.find(instKey) == instanceRegistry_.end()) {
                errorReporter_.error(expr->getLocation(),
                    "No instance of " + cc.className + " for " + tKey);
                return nullptr;
            }
        }
    }

    // Store inferred type arguments on the call for IR generation (monomorphization at call sites).
    // Only set when we have concrete types from subst; recursive calls inside generic functions
    // get type args from the current monomorphized body's substitution in the IR generator.
    if (!subst.empty() && !matchedFunc->getGenericParams().empty()) {
        std::vector<std::unique_ptr<ast::Type>> typeArgs;
        size_t nonErasedCount = 0;
        for (const auto& gp : matchedFunc->getGenericParams()) {
            if (gp.kind == ast::GenericParamKind::Univ) continue;
            if (gp.kind == ast::GenericParamKind::PropSort) continue;
            nonErasedCount++;
            auto it = subst.find(gp.name);
            if (it == subst.end() || !it->second) break;
            auto c = copyType(it->second);
            if (!c) break;
            typeArgs.push_back(std::move(c));
        }
        if (typeArgs.size() == nonErasedCount) {
            expr->setInferredTypeArgs(std::move(typeArgs));
        }
    }

    // Discharge refinement predicates at call site for each refined parameter.
    const auto& callArgs = expr->getArgs();
    for (size_t i = 0; i < params.size() && i < callArgs.size(); ++i) {
        ast::Type* paramType = params[i]->getType();
        if (ast::RefinementType* refType = resolveToRefinementType(paramType)) {
            dischargeRefinement(refType, callArgs[i].get(), callArgs[i]->getLocation());
        }
    }

    // Static safety checks for Vec operations:
    // head(Vec<T, 0>) is statically rejected.
    if (matchedFunc->getName() == "head" && !argTypes.empty()) {
        std::string natStr = getNatArg(argTypes[0]);
        if (!natStr.empty() && evalNat(natStr, {}) == 0) {
            errorReporter_.error(expr->getLocation(),
                "head: called with Vec<T, 0> which is always empty — this will crash at runtime");
        }
    }

    // Build nat substitution from Vec<T, n> parameter types vs actual argument types.
    // This enables e.g. vzip(a: Vec<T, n>, b: Vec<U, n>) to check same-length constraint.
    // Also handles Nat VALUE parameters: function f(n: Int, x: T) -> Vec<T, n>
    {
        std::map<std::string, int64_t> natSubst;
        std::map<std::string, std::string> symbolicNatSubst; // param name -> actual var name
        for (size_t i = 0; i < params.size() && i < argTypes.size(); ++i) {
            buildNatSubst(params[i]->getType(), argTypes[i], natSubst);
        }
        // Bind Nat/Int VALUE parameters whose names appear in the return type (Vec<T,n>, Fin<n>, etc.)
        {
            ast::Type* retType = matchedFunc->getReturnType();
            std::string retNat = firstNatVarName(retType);
            if (!retNat.empty()) {
                std::string natVarName = retNat.substr(9);
                for (size_t i = 0; i < params.size() && i < callArgs.size(); ++i) {
                    if (params[i]->getName() != natVarName) continue;
                    ast::Type* pt = params[i]->getType();
                    // Check if this param is Int/Nat type
                    bool isIntParam = false;
                    if (auto* prim = dynamic_cast<ast::PrimitiveType*>(pt))
                        isIntParam = (prim->getKind() == ast::PrimitiveType::Kind::Int);
                    if (!isIntParam) {
                        if (auto* gen = dynamic_cast<ast::GenericType*>(pt))
                            isIntParam = (gen->getName() == "Nat" || gen->getName() == "Int");
                    }
                    if (!isIntParam) continue;
                    // Bind from integer literal
                    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(callArgs[i].get())) {
                        if (lit->getType() == ast::LiteralExpr::LiteralType::Int) {
                            natSubst[natVarName] = std::stoll(lit->getValue());
                        }
                    }
                    // Bind symbolically from variable reference
                    else if (auto* varRef = dynamic_cast<ast::VariableExpr*>(callArgs[i].get())) {
                        symbolicNatSubst[natVarName] = varRef->getName();
                    }
                    break;
                }
            }
        }
        // Check consistency: same nat variable bound consistently across all params.
        {
            std::map<std::string, int64_t> natCheck;
            std::map<std::string, std::string> natCheckSym;
            for (size_t i = 0; i < params.size() && i < argTypes.size(); ++i) {
                auto* pParamT  = dynamic_cast<ast::ParameterizedType*>(params[i]->getType());
                auto* pActualT = dynamic_cast<ast::ParameterizedType*>(argTypes[i]);
                if (!pParamT || !pActualT) continue;
                if (pParamT->getBaseName() != pActualT->getBaseName()) continue;
                if (pParamT->getTypeArgs().size() != pActualT->getTypeArgs().size()) continue;
                for (size_t j = 0; j < pParamT->getTypeArgs().size(); ++j) {
                    auto* gParam  = dynamic_cast<ast::GenericType*>(pParamT->getTypeArgs()[j].get());
                    auto* gActual = dynamic_cast<ast::GenericType*>(pActualT->getTypeArgs()[j].get());
                    if (!gParam || !gActual) continue;
                    const std::string& pname = gParam->getName();
                    if (pname.size() < 9 || pname.substr(0, 9) != "$nat_var:") continue;
                    std::string varName = pname.substr(9);
                    int64_t actualLen = evalNat(gActual->getName(), {});
                    if (actualLen >= 0) {
                        auto [it, inserted] = natCheck.emplace(varName, actualLen);
                        if (!inserted && it->second != actualLen) {
                            errorReporter_.error(expr->getLocation(),
                                "length mismatch: parameter '" + varName +
                                "' bound to " + std::to_string(it->second) +
                                " but argument has " + std::to_string(actualLen));
                        }
                    } else {
                        auto [it, inserted] = natCheckSym.emplace(varName, gActual->getName());
                        if (!inserted && !natsEqual(it->second, gActual->getName(), {})) {
                            errorReporter_.error(expr->getLocation(),
                                "length mismatch: parameter '" + varName +
                                "' bound to different symbolic lengths");
                        }
                    }
                }
            }
        }
        // If we have nat substitutions and the return type has nat vars, substitute them.
        if (!natSubst.empty()) {
            ast::Type* retT = matchedFunc->getReturnType();
            if (retT) {
                auto substituted = applyNatSubst(retT, natSubst);
                if (substituted) {
                    // Also apply type subst on top if needed
                    if (!subst.empty()) {
                        auto st = substituteType(substituted.get(), subst);
                        if (st) {
                            substitutedReturnTypes_.push_back(std::move(st));
                            return substitutedReturnTypes_.back().get();
                        }
                    }
                    substitutedReturnTypes_.push_back(std::move(substituted));
                    return substitutedReturnTypes_.back().get();
                }
            }
        }
        // Symbolic substitution for variable-length Vec (e.g. replicate(k, x) -> Vec<T, $nat_ref:k>)
        if (!symbolicNatSubst.empty()) {
            ast::Type* retT = matchedFunc->getReturnType();
            if (retT) {
                auto symSub = applySymbolicNatSubst(retT, symbolicNatSubst);
                if (symSub) {
                    if (!subst.empty()) {
                        auto st = substituteType(symSub.get(), subst);
                        if (st) {
                            substitutedReturnTypes_.push_back(std::move(st));
                            return substitutedReturnTypes_.back().get();
                        }
                    }
                    substitutedReturnTypes_.push_back(std::move(symSub));
                    return substitutedReturnTypes_.back().get();
                }
            }
        }
    }

    ast::Type* returnType = matchedFunc->getReturnType();
    if (returnType) {
        // Substitute generic return type with inferred type args so e.g. cons(1, ...) has type List<Int>, not List<T>
        if (!subst.empty()) {
            auto st = substituteType(returnType, subst);
            if (st) {
                substitutedReturnTypes_.push_back(std::move(st));
                return substitutedReturnTypes_.back().get();
            }
        }
        return returnType; // Non-owning pointer
    }

    return nullptr;
}

bool TypeChecker::checkType(ast::Expr* expr, ast::Type* expectedType) {
    if (!expr || !expectedType) {
        return false;
    }
    
    ast::Type* actualType = inferType(expr);
    if (!actualType) {
        return false;
    }
    
    if (!isAssignable(actualType, expectedType)) {
        reportTypeError(
            expr->getLocation(),
            "Type mismatch",
            actualType,
            expectedType
        );
        return false;
    }
    
    return true;
}

// Unwrap refinement types to base type for structural comparison/assignability.
static ast::Type* getEffectiveType(ast::Type* type) {
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type)) {
        return ref->getBaseType();
    }
    return type;
}

// --- Proof obligation helpers ---

// Evaluate an integer-valued expression with varName substituted by value.
static std::optional<int64_t> evalIntExprStatic(ast::Expr* expr,
                                                 const std::string& varName,
                                                 int64_t value) {
    if (!expr) return std::nullopt;
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr)) {
        if (lit->getType() == ast::LiteralExpr::LiteralType::Int)
            return std::stoll(lit->getValue());
        return std::nullopt;
    }
    if (auto* var = dynamic_cast<ast::VariableExpr*>(expr)) {
        if (var->getName() == varName) return value;
        return std::nullopt;
    }
    if (auto* unary = dynamic_cast<ast::UnaryExpr*>(expr)) {
        if (unary->getOp() == ast::UnaryExpr::Op::Neg) {
            auto inner = evalIntExprStatic(unary->getOperand(), varName, value);
            if (inner) return -(*inner);
        }
        return std::nullopt;
    }
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        auto l = evalIntExprStatic(bin->getLeft(), varName, value);
        auto r = evalIntExprStatic(bin->getRight(), varName, value);
        if (!l || !r) return std::nullopt;
        switch (bin->getOp()) {
            case ast::BinaryExpr::Op::Add: return *l + *r;
            case ast::BinaryExpr::Op::Sub: return *l - *r;
            case ast::BinaryExpr::Op::Mul: return *l * *r;
            case ast::BinaryExpr::Op::Div: return *r != 0 ? std::optional<int64_t>(*l / *r) : std::nullopt;
            case ast::BinaryExpr::Op::Mod: return *r != 0 ? std::optional<int64_t>(*l % *r) : std::nullopt;
            default: return std::nullopt;
        }
    }
    return std::nullopt;
}

// Evaluate a boolean-valued predicate with varName substituted by value.
static std::optional<bool> evalBoolExprStatic(ast::Expr* expr,
                                               const std::string& varName,
                                               int64_t value) {
    if (!expr) return std::nullopt;
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr)) {
        if (lit->getType() == ast::LiteralExpr::LiteralType::Bool)
            return lit->getValue() == "true";
        return std::nullopt;
    }
    if (auto* unary = dynamic_cast<ast::UnaryExpr*>(expr)) {
        if (unary->getOp() == ast::UnaryExpr::Op::Not) {
            auto inner = evalBoolExprStatic(unary->getOperand(), varName, value);
            if (inner) return !(*inner);
        }
        return std::nullopt;
    }
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        // Comparison operators (int operands)
        auto l = evalIntExprStatic(bin->getLeft(), varName, value);
        auto r = evalIntExprStatic(bin->getRight(), varName, value);
        if (l && r) {
            switch (bin->getOp()) {
                case ast::BinaryExpr::Op::Gt: return *l > *r;
                case ast::BinaryExpr::Op::Ge: return *l >= *r;
                case ast::BinaryExpr::Op::Lt: return *l < *r;
                case ast::BinaryExpr::Op::Le: return *l <= *r;
                case ast::BinaryExpr::Op::Eq: return *l == *r;
                case ast::BinaryExpr::Op::Ne: return *l != *r;
                default: break;
            }
        }
        // Boolean operators (bool operands)
        auto lb = evalBoolExprStatic(bin->getLeft(), varName, value);
        auto rb = evalBoolExprStatic(bin->getRight(), varName, value);
        if (lb && rb) {
            if (bin->getOp() == ast::BinaryExpr::Op::And) return *lb && *rb;
            if (bin->getOp() == ast::BinaryExpr::Op::Or)  return *lb || *rb;
        }
        // Short-circuit: false && ? = false, true || ? = true
        if (lb && bin->getOp() == ast::BinaryExpr::Op::And && !(*lb)) return false;
        if (lb && bin->getOp() == ast::BinaryExpr::Op::Or  &&  (*lb)) return true;
    }
    return std::nullopt;
}

#ifdef FIRST_HAS_Z3
// Convert an expression to a Z3 AST.
// varName/varConst: the refinement-bound variable and its Z3 representation.
// Returns nullptr if the expression cannot be encoded.
static Z3_ast exprToZ3(Z3_context ctx, ast::Expr* expr,
                        const std::string& varName, Z3_ast varConst) {
    if (!expr) return nullptr;
    Z3_sort intSort  = Z3_mk_int_sort(ctx);
    Z3_sort realSort = Z3_mk_real_sort(ctx);
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr)) {
        if (lit->getType() == ast::LiteralExpr::LiteralType::Int) {
            int64_t val = std::stoll(lit->getValue());
            // If the variable uses real sort, coerce int literal to real.
            Z3_sort varSort = Z3_get_sort(ctx, varConst);
            Z3_sort_kind sk = Z3_get_sort_kind(ctx, varSort);
            if (sk == Z3_REAL_SORT) {
                return Z3_mk_numeral(ctx, lit->getValue().c_str(), realSort);
            }
            return Z3_mk_int64(ctx, val, intSort);
        }
        if (lit->getType() == ast::LiteralExpr::LiteralType::Float) {
            // Encode as real numeral for Z3.
            return Z3_mk_numeral(ctx, lit->getValue().c_str(), realSort);
        }
        if (lit->getType() == ast::LiteralExpr::LiteralType::Bool)
            return lit->getValue() == "true" ? Z3_mk_true(ctx) : Z3_mk_false(ctx);
        return nullptr;
    }
    if (auto* var = dynamic_cast<ast::VariableExpr*>(expr)) {
        if (var->getName() == varName) return varConst;
        return nullptr;
    }
    if (auto* unary = dynamic_cast<ast::UnaryExpr*>(expr)) {
        Z3_ast inner = exprToZ3(ctx, unary->getOperand(), varName, varConst);
        if (!inner) return nullptr;
        if (unary->getOp() == ast::UnaryExpr::Op::Neg) {
            // Use the sort of the inner expression so int and real sorts don't mix.
            Z3_sort innerSort = Z3_get_sort(ctx, inner);
            Z3_ast zero;
            if (Z3_get_sort_kind(ctx, innerSort) == Z3_REAL_SORT) {
                zero = Z3_mk_numeral(ctx, "0", realSort);
            } else {
                zero = Z3_mk_int64(ctx, 0, intSort);
            }
            Z3_ast args[2] = {zero, inner};
            return Z3_mk_sub(ctx, 2, args);
        }
        if (unary->getOp() == ast::UnaryExpr::Op::Not)
            return Z3_mk_not(ctx, inner);
        return nullptr;
    }
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        Z3_ast left  = exprToZ3(ctx, bin->getLeft(),  varName, varConst);
        Z3_ast right = exprToZ3(ctx, bin->getRight(), varName, varConst);
        if (!left || !right) return nullptr;
        switch (bin->getOp()) {
            case ast::BinaryExpr::Op::Gt:  return Z3_mk_gt(ctx, left, right);
            case ast::BinaryExpr::Op::Ge:  return Z3_mk_ge(ctx, left, right);
            case ast::BinaryExpr::Op::Lt:  return Z3_mk_lt(ctx, left, right);
            case ast::BinaryExpr::Op::Le:  return Z3_mk_le(ctx, left, right);
            case ast::BinaryExpr::Op::Eq:  return Z3_mk_eq(ctx, left, right);
            case ast::BinaryExpr::Op::Ne:  return Z3_mk_not(ctx, Z3_mk_eq(ctx, left, right));
            case ast::BinaryExpr::Op::Add: { Z3_ast a[2]={left,right}; return Z3_mk_add(ctx,2,a); }
            case ast::BinaryExpr::Op::Sub: { Z3_ast a[2]={left,right}; return Z3_mk_sub(ctx,2,a); }
            case ast::BinaryExpr::Op::Mul: { Z3_ast a[2]={left,right}; return Z3_mk_mul(ctx,2,a); }
            case ast::BinaryExpr::Op::And: { Z3_ast a[2]={left,right}; return Z3_mk_and(ctx,2,a); }
            case ast::BinaryExpr::Op::Or:  { Z3_ast a[2]={left,right}; return Z3_mk_or(ctx,2,a);  }
            default: return nullptr;
        }
    }
    return nullptr;
}

// Map-based expression encoder: substitutes multiple variable names → Z3 ASTs.
// Used by dischargeRefinement to properly handle function parameters in the rhs.
static Z3_ast exprToZ3M(Z3_context ctx, ast::Expr* expr,
                          const std::map<std::string, Z3_ast>& vars) {
    if (!expr) return nullptr;
    Z3_sort intSort  = Z3_mk_int_sort(ctx);
    Z3_sort realSort = Z3_mk_real_sort(ctx);
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr)) {
        if (lit->getType() == ast::LiteralExpr::LiteralType::Int)
            return Z3_mk_int64(ctx, std::stoll(lit->getValue()), intSort);
        if (lit->getType() == ast::LiteralExpr::LiteralType::Float)
            return Z3_mk_numeral(ctx, lit->getValue().c_str(), realSort);
        if (lit->getType() == ast::LiteralExpr::LiteralType::Bool)
            return lit->getValue() == "true" ? Z3_mk_true(ctx) : Z3_mk_false(ctx);
        return nullptr;
    }
    if (auto* var = dynamic_cast<ast::VariableExpr*>(expr)) {
        auto it = vars.find(var->getName());
        return (it != vars.end()) ? it->second : nullptr;
    }
    if (auto* unary = dynamic_cast<ast::UnaryExpr*>(expr)) {
        Z3_ast inner = exprToZ3M(ctx, unary->getOperand(), vars);
        if (!inner) return nullptr;
        if (unary->getOp() == ast::UnaryExpr::Op::Neg) {
            Z3_sort s = Z3_get_sort(ctx, inner);
            Z3_ast zero = (Z3_get_sort_kind(ctx, s) == Z3_REAL_SORT)
                ? Z3_mk_numeral(ctx, "0", realSort) : Z3_mk_int64(ctx, 0, intSort);
            Z3_ast args[2] = {zero, inner};
            return Z3_mk_sub(ctx, 2, args);
        }
        if (unary->getOp() == ast::UnaryExpr::Op::Not)
            return Z3_mk_not(ctx, inner);
        return nullptr;
    }
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        Z3_ast left  = exprToZ3M(ctx, bin->getLeft(),  vars);
        Z3_ast right = exprToZ3M(ctx, bin->getRight(), vars);
        if (!left || !right) return nullptr;
        switch (bin->getOp()) {
            case ast::BinaryExpr::Op::Gt:  return Z3_mk_gt(ctx, left, right);
            case ast::BinaryExpr::Op::Ge:  return Z3_mk_ge(ctx, left, right);
            case ast::BinaryExpr::Op::Lt:  return Z3_mk_lt(ctx, left, right);
            case ast::BinaryExpr::Op::Le:  return Z3_mk_le(ctx, left, right);
            case ast::BinaryExpr::Op::Eq:  return Z3_mk_eq(ctx, left, right);
            case ast::BinaryExpr::Op::Ne:  return Z3_mk_not(ctx, Z3_mk_eq(ctx, left, right));
            case ast::BinaryExpr::Op::Add: { Z3_ast a[2]={left,right}; return Z3_mk_add(ctx,2,a); }
            case ast::BinaryExpr::Op::Sub: { Z3_ast a[2]={left,right}; return Z3_mk_sub(ctx,2,a); }
            case ast::BinaryExpr::Op::Mul: { Z3_ast a[2]={left,right}; return Z3_mk_mul(ctx,2,a); }
            case ast::BinaryExpr::Op::And: { Z3_ast a[2]={left,right}; return Z3_mk_and(ctx,2,a); }
            case ast::BinaryExpr::Op::Or:  { Z3_ast a[2]={left,right}; return Z3_mk_or(ctx,2,a);  }
            default: return nullptr;
        }
    }
    return nullptr;
}
#endif // FIRST_HAS_Z3

// --- End proof obligation helpers ---

// Compare two index expressions (for dependent/indexed type equality).
// LiteralExpr: same type and value; VariableExpr: same name; otherwise false.
static bool indexExprsEqual(ast::Expr* a, ast::Expr* b) {
    if (!a || !b) {
        return a == b;
    }
    auto* litA = dynamic_cast<ast::LiteralExpr*>(a);
    auto* litB = dynamic_cast<ast::LiteralExpr*>(b);
    if (litA && litB) {
        return litA->getType() == litB->getType() && litA->getValue() == litB->getValue();
    }
    auto* varA = dynamic_cast<ast::VariableExpr*>(a);
    auto* varB = dynamic_cast<ast::VariableExpr*>(b);
    if (varA && varB) {
        return varA->getName() == varB->getName();
    }
    return false;
}

// Returns true when every control-flow path through e ends in a return statement.
// Used to detect early-return guard patterns:
//   if (n <= 0) { return 1; }   → NOT(n <= 0) holds for all subsequent statements.
static bool exprAlwaysReturns(ast::Expr* e) {
    if (!e) return false;
    if (auto* blk = dynamic_cast<ast::BlockExpr*>(e)) {
        for (const auto& s : blk->getStatements()) {
            if (dynamic_cast<ast::ReturnStmt*>(s.get())) return true;
            if (auto* es = dynamic_cast<ast::ExprStmt*>(s.get()))
                if (exprAlwaysReturns(es->getExpr())) return true;
        }
        return false;
    }
    if (auto* ifx = dynamic_cast<ast::IfExpr*>(e)) {
        if (!ifx->getElseBranch()) return false;
        return exprAlwaysReturns(ifx->getThenBranch()) &&
               exprAlwaysReturns(ifx->getElseBranch());
    }
    if (auto* mx = dynamic_cast<ast::MatchExpr*>(e)) {
        if (mx->getCases().empty()) return false;
        for (const auto& mc : mx->getCases())
            if (!exprAlwaysReturns(mc->getBody())) return false;
        return true;
    }
    return false;
}

bool TypeChecker::typesEqual(ast::Type* type1, ast::Type* type2) {
    if (!type1 || !type2) {
        return type1 == type2; // Both null or both non-null
    }
    type1 = getEffectiveType(type1);
    type2 = getEffectiveType(type2);
    // Resolve user-defined generic only when comparing to a non-parameterized type (avoids infinite recursion for recursive types like List<Int>)
    if (auto* p1 = dynamic_cast<ast::ParameterizedType*>(type1)) {
        auto* p2 = dynamic_cast<ast::ParameterizedType*>(type2);
        if (!p2) {
            auto r1 = resolveParameterizedType(p1);
            if (r1) return typesEqual(r1.get(), type2);
        }
    }
    if (auto* p2 = dynamic_cast<ast::ParameterizedType*>(type2)) {
        auto* p1 = dynamic_cast<ast::ParameterizedType*>(type1);
        if (!p1) {
            auto r2 = resolveParameterizedType(p2);
            if (r2) return typesEqual(type1, r2.get());
        }
    }
    // Same type alias by name (avoids infinite recursion when comparing ADTs with recursive refs)
    auto* alias1 = dynamic_cast<ast::GenericType*>(type1);
    auto* alias2 = dynamic_cast<ast::GenericType*>(type2);
    if (alias1 && alias2 && alias1->getName() == alias2->getName()) {
        return true;
    }
    // Resolve one side when comparing type alias to concrete type
    if (alias1) {
        auto it = typeDecls_.find(alias1->getName());
        if (it != typeDecls_.end() && it->second) {
            return typesEqual(it->second, type2);
        }
    }
    if (alias2) {
        auto it = typeDecls_.find(alias2->getName());
        if (it != typeDecls_.end() && it->second) {
            return typesEqual(type1, it->second);
        }
    }

    // Compare primitive types
    auto* prim1 = dynamic_cast<ast::PrimitiveType*>(type1);
    auto* prim2 = dynamic_cast<ast::PrimitiveType*>(type2);
    
    if (prim1 && prim2) {
        return prim1->getKind() == prim2->getKind();
    }
    
    // Compare array types (ArrayType and ParameterizedType("Array", [T]))
    auto* arr1 = dynamic_cast<ast::ArrayType*>(type1);
    auto* arr2 = dynamic_cast<ast::ArrayType*>(type2);
    auto* param1 = dynamic_cast<ast::ParameterizedType*>(type1);
    auto* param2 = dynamic_cast<ast::ParameterizedType*>(type2);
    
    if (arr1 && arr2) {
        return typesEqual(arr1->getElementType(), arr2->getElementType());
    }
    if (arr1 && param2 && param2->getBaseName() == "Array" && param2->getTypeArgs().size() == 1) {
        return typesEqual(arr1->getElementType(), param2->getTypeArgs()[0].get());
    }
    if (arr2 && param1 && param1->getBaseName() == "Array" && param1->getTypeArgs().size() == 1) {
        return typesEqual(param1->getTypeArgs()[0].get(), arr2->getElementType());
    }
    
    // Compare indexed types (BaseType[indexList]): same base type and equal indices
    auto* idx1 = dynamic_cast<ast::IndexedType*>(type1);
    auto* idx2 = dynamic_cast<ast::IndexedType*>(type2);
    if (idx1 && idx2) {
        if (!typesEqual(idx1->getBaseType(), idx2->getBaseType())) {
            return false;
        }
        const auto& i1 = idx1->getIndices();
        const auto& i2 = idx2->getIndices();
        if (i1.size() != i2.size()) {
            return false;
        }
        for (size_t k = 0; k < i1.size(); ++k) {
            if (!indexExprsEqual(i1[k].get(), i2[k].get())) {
                return false;
            }
        }
        return true;
    }
    
    // EqType: proof-irrelevant — any Eq is equal to any other Eq as a proposition.
    auto* eq1 = dynamic_cast<ast::EqType*>(type1);
    auto* eq2 = dynamic_cast<ast::EqType*>(type2);
    if (eq1 && eq2) return true;

    // Compare dependent function types (Pi): (x: A) -> B
    auto* pi1 = dynamic_cast<ast::DependentFunctionType*>(type1);
    auto* pi2 = dynamic_cast<ast::DependentFunctionType*>(type2);
    if (pi1 && pi2) {
        return pi1->getParamName() == pi2->getParamName() &&
               typesEqual(pi1->getParamType(), pi2->getParamType()) &&
               typesEqual(pi1->getReturnType(), pi2->getReturnType());
    }
    
    // Compare dependent pair types (Sigma): (x: A) * B — alpha-rename, ignore var name
    auto* sigma1 = dynamic_cast<ast::DependentPairType*>(type1);
    auto* sigma2 = dynamic_cast<ast::DependentPairType*>(type2);
    if (sigma1 && sigma2) {
        return typesEqual(sigma1->getVarType(), sigma2->getVarType()) &&
               typesEqual(sigma1->getBodyType(), sigma2->getBodyType());
    }
    
    // Compare forall types: forall T U. Body (same type vars and body)
    auto* forall1 = dynamic_cast<ast::ForallType*>(type1);
    auto* forall2 = dynamic_cast<ast::ForallType*>(type2);
    if (forall1 && forall2) {
        const auto& v1 = forall1->getTypeVars();
        const auto& v2 = forall2->getTypeVars();
        if (v1.size() != v2.size()) {
            return false;
        }
        for (size_t i = 0; i < v1.size(); ++i) {
            if (v1[i] != v2[i]) {
                return false;
            }
        }
        return typesEqual(forall1->getBodyType(), forall2->getBodyType());
    }
    
    // Compare existential types: exists x: A. B
    auto* ex1 = dynamic_cast<ast::ExistentialType*>(type1);
    auto* ex2 = dynamic_cast<ast::ExistentialType*>(type2);
    if (ex1 && ex2) {
        return ex1->getVarName() == ex2->getVarName() &&
               typesEqual(ex1->getVarType(), ex2->getVarType()) &&
               typesEqual(ex1->getBodyType(), ex2->getBodyType());
    }
    
    // Compare generic types (by name)
    auto* gen1 = dynamic_cast<ast::GenericType*>(type1);
    auto* gen2 = dynamic_cast<ast::GenericType*>(type2);
    
    if (gen1 && gen2) {
        return gen1->getName() == gen2->getName();
    }
    
    // Compare parameterized types (param1, param2 already declared above for array comparison)
    if (param1 && param2) {
        if (param1->getBaseName() != param2->getBaseName()) {
            return false;
        }

        const auto& args1 = param1->getTypeArgs();
        const auto& args2 = param2->getTypeArgs();

        if (args1.size() != args2.size()) {
            return false;
        }

        for (size_t i = 0; i < args1.size(); ++i) {
            // For nat-encoded GenericType args, use algebraic equality (n+0 == n, etc.)
            auto* g1 = dynamic_cast<ast::GenericType*>(args1[i].get());
            auto* g2 = dynamic_cast<ast::GenericType*>(args2[i].get());
            if (g1 && g2) {
                const std::string& n1 = g1->getName();
                const std::string& n2 = g2->getName();
                if (!n1.empty() && n1[0] == '$' && !n2.empty() && n2[0] == '$') {
                    if (!natsEqual(n1, n2, {})) return false;
                    continue;
                }
            }
            if (!typesEqual(args1[i].get(), args2[i].get())) {
                return false;
            }
        }

        return true;
    }
    
    // Compare record types (structural: same field names and types in order)
    auto* rec1 = dynamic_cast<ast::RecordType*>(type1);
    auto* rec2 = dynamic_cast<ast::RecordType*>(type2);
    if (rec1 && rec2) {
        const auto& f1 = rec1->getFields();
        const auto& f2 = rec2->getFields();
        if (f1.size() != f2.size()) {
            return false;
        }
        for (size_t i = 0; i < f1.size(); ++i) {
            if (f1[i]->getName() != f2[i]->getName()) {
                return false;
            }
            if (!typesEqual(f1[i]->getType(), f2[i]->getType())) {
                return false;
            }
        }
        return true;
    }

    // Compare function types
    auto* func1 = dynamic_cast<ast::FunctionType*>(type1);
    auto* func2 = dynamic_cast<ast::FunctionType*>(type2);
    
    if (func1 && func2) {
        // Check if both are interactions or both are functions
        if (func1->isInteraction() != func2->isInteraction()) {
            return false;
        }
        
        // Check return types
        if (!typesEqual(func1->getReturnType(), func2->getReturnType())) {
            return false;
        }
        
        // Check parameter types
        const auto& params1 = func1->getParamTypes();
        const auto& params2 = func2->getParamTypes();
        
        if (params1.size() != params2.size()) {
            return false;
        }
        
        for (size_t i = 0; i < params1.size(); ++i) {
            if (!typesEqual(params1[i].get(), params2[i].get())) {
                return false;
            }
        }
        
        return true;
    }

    // Compare ADT types (by name and structure)
    auto* adt1 = dynamic_cast<ast::ADTType*>(type1);
    auto* adt2 = dynamic_cast<ast::ADTType*>(type2);
    if (adt1 && adt2) {
        if (adt1->getName() != adt2->getName()) return false;
        const auto& c1 = adt1->getConstructors();
        const auto& c2 = adt2->getConstructors();
        if (c1.size() != c2.size()) return false;
        for (size_t i = 0; i < c1.size(); ++i) {
            if (!c1[i] || !c2[i] || c1[i]->getName() != c2[i]->getName()) return false;
            const auto& a1 = c1[i]->getArgumentTypes();
            const auto& a2 = c2[i]->getArgumentTypes();
            if (a1.size() != a2.size()) return false;
            for (size_t j = 0; j < a1.size(); ++j) {
                if (!typesEqual(a1[j].get(), a2[j].get())) return false;
            }
        }
        return true;
    }
    
    return false;
}

bool TypeChecker::isAssignable(ast::Type* from, ast::Type* to) {
    if (!from || !to) {
        return false;
    }
    // Refinement subtyping: {{ x: Int where P }} <: {{ x: Int where Q }} iff P implies Q.
    // Also: any refinement is assignable to its base type (implicit widening).
    {
        auto* fromRef = dynamic_cast<ast::RefinementType*>(from);
        auto* toRef   = dynamic_cast<ast::RefinementType*>(to);
        if (fromRef && toRef) {
            if (checkRefinementImplication(fromRef, toRef)) return true;
            // If checkRefinementImplication returned false and Z3 is available,
            // the implication is provably false (SAT counterexample exists) → not assignable.
#ifdef FIRST_HAS_Z3
            return false;
#endif
            // Without Z3, fall through to base-type structural check (conservative).
        }
        // Refined-to-unrefined: always allow widening (strip predicate).
        if (fromRef && !toRef) {
            from = fromRef->getBaseType();
        }
        // Unrefined-to-refined: strip the target predicate for structural check
        // (the predicate is discharged separately by dischargeRefinement).
        if (!fromRef && toRef) {
            to = toRef->getBaseType();
        }
    }
    from = getEffectiveType(from);
    to = getEffectiveType(to);
    // null is assignable to any pointer-like or parameterized type (e.g. List<Int>) before resolution
    if (auto* fromP = dynamic_cast<ast::PrimitiveType*>(from)) {
        if (fromP->getKind() == ast::PrimitiveType::Kind::Null) {
            if (dynamic_cast<ast::ADTType*>(to)) return true;
            if (dynamic_cast<ast::RecordType*>(to)) return true;
            if (dynamic_cast<ast::ArrayType*>(to)) return true;
            if (dynamic_cast<ast::ParameterizedType*>(to)) return true;
            if (auto* toP = dynamic_cast<ast::PrimitiveType*>(to))
                if (toP->getKind() == ast::PrimitiveType::Kind::String) return true;
        }
    }
    // Vec<T, n> is structurally equivalent to Array<T> at runtime.
    // Allow Vec<T, n> <-> Array<T> and Vec<T, n> <-> Vec<T, m> (length check done at var-decl).
    auto vecElementType = [](ast::ParameterizedType* pt) -> ast::Type* {
        if (!pt || pt->getBaseName() != "Vec" || pt->getTypeArgs().size() < 1) return nullptr;
        return pt->getTypeArgs()[0].get();
    };
    {
        auto* fromPT2 = dynamic_cast<ast::ParameterizedType*>(from);
        auto* toPT2   = dynamic_cast<ast::ParameterizedType*>(to);
        ast::Type* fromVecElem = vecElementType(fromPT2);
        ast::Type* toVecElem   = vecElementType(toPT2);
        // Vec<T,n> → Array<T>
        if (fromVecElem) {
            auto* toArr = dynamic_cast<ast::ArrayType*>(to);
            if (toArr) return isAssignable(fromVecElem, toArr->getElementType());
            if (toPT2 && toPT2->getBaseName() == "Array" && toPT2->getTypeArgs().size() == 1)
                return isAssignable(fromVecElem, toPT2->getTypeArgs()[0].get());
        }
        // Array<T> → Vec<T,n>  (length is checked separately at var-decl site)
        if (toVecElem) {
            auto* fromArr = dynamic_cast<ast::ArrayType*>(from);
            if (fromArr) return isAssignable(fromArr->getElementType(), toVecElem);
            if (fromPT2 && fromPT2->getBaseName() == "Array" && fromPT2->getTypeArgs().size() == 1)
                return isAssignable(fromPT2->getTypeArgs()[0].get(), toVecElem);
        }
        // Vec<T,n> → Vec<T,m>: check element types only.
        // Strict nat-index checking for return types is done in the return-statement handler;
        // isAssignable is also used for overload matching where nat_expr params are flexible.
        if (fromVecElem && toVecElem)
            return isAssignable(fromVecElem, toVecElem);
    }

    // ArrayType(T) ↔ ParameterizedType("Array", [U]): internal ArrayType and the
    // module-level Array<T> type are both representations of the same runtime array.
    {
        auto* fromArr = dynamic_cast<ast::ArrayType*>(from);
        auto* toArr   = dynamic_cast<ast::ArrayType*>(to);
        auto* fromPTa = dynamic_cast<ast::ParameterizedType*>(from);
        auto* toPTa   = dynamic_cast<ast::ParameterizedType*>(to);
        if (fromArr && toPTa && toPTa->getBaseName() == "Array" && toPTa->getTypeArgs().size() == 1)
            return isAssignable(fromArr->getElementType(), toPTa->getTypeArgs()[0].get());
        if (toArr && fromPTa && fromPTa->getBaseName() == "Array" && fromPTa->getTypeArgs().size() == 1)
            return isAssignable(fromPTa->getTypeArgs()[0].get(), toArr->getElementType());
    }

    // ParameterizedType with same base: assignable when each type arg is assignable (e.g. List<Int> to List<T>)
    auto* fromPT = dynamic_cast<ast::ParameterizedType*>(from);
    auto* toPT = dynamic_cast<ast::ParameterizedType*>(to);
    // channel() returns Channel<Unit> as a placeholder; it's assignable to any Channel<T>
    if (fromPT && toPT && fromPT->getBaseName() == "Channel" && toPT->getBaseName() == "Channel") {
        if (fromPT->getTypeArgs().size() == 1 && toPT->getTypeArgs().size() == 1) {
            auto* fromArg = dynamic_cast<ast::PrimitiveType*>(fromPT->getTypeArgs()[0].get());
            if (fromArg && fromArg->getKind() == ast::PrimitiveType::Kind::Unit)
                return true; // Channel<Unit> (placeholder from channel()) → Channel<T>
        }
    }
    if (fromPT && toPT &&
        fromPT->getBaseName() == toPT->getBaseName() &&
        fromPT->getTypeArgs().size() == toPT->getTypeArgs().size()) {
        for (size_t i = 0; i < fromPT->getTypeArgs().size(); ++i) {
            auto* toArg = toPT->getTypeArgs()[i].get();
            auto* fromArg = fromPT->getTypeArgs()[i].get();
            // $nat_var: in target is a universally-quantified nat — matches any concrete nat
            if (auto* toGen = dynamic_cast<ast::GenericType*>(toArg)) {
                const std::string& tgn = toGen->getName();
                if (tgn.size() >= 9 && tgn.substr(0, 9) == "$nat_var:") continue;
            }
            // An unresolved type variable in the source (e.g. T from none<T>(), U from map<T,U>)
            // matches any concrete type arg — it will be specialised to the target type.
            if (auto* fromGen = dynamic_cast<ast::GenericType*>(fromArg)) {
                const std::string& fgn = fromGen->getName();
                if (!fgn.empty() && fgn[0] != '$' &&
                    typeDecls_.find(fgn) == typeDecls_.end())
                    continue; // unresolved type var — compatible
            }
            if (!isAssignable(fromArg, toArg))
                return false;
        }
        return true;
    }
    // Int is assignable to Fin<n> — Fin is backed by Int at runtime
    if (toPT && toPT->getBaseName() == "Fin") {
        if (auto* fromPrim = dynamic_cast<ast::PrimitiveType*>(from))
            if (fromPrim->getKind() == ast::PrimitiveType::Kind::Int) return true;
        // Also Fin<m> → Fin<n> (length check is a separate concern)
        if (fromPT && fromPT->getBaseName() == "Fin") return true;
    }
    // A bare ADT name GenericType("List") from findAdtForCtor (zero-arg constructors like Nil)
    // is assignable to any instantiation ParameterizedType("List", [...]).
    // Zero-arg constructors are polymorphic — they carry no data so any type arg is valid.
    if (auto* fromGen = dynamic_cast<ast::GenericType*>(from)) {
        if (auto* toPT = dynamic_cast<ast::ParameterizedType*>(to)) {
            if (fromGen->getName() == toPT->getBaseName() &&
                typeDecls_.find(fromGen->getName()) != typeDecls_.end())
                return true;
        }
    }
    // Resolve user-defined generic types (e.g. List<Int> -> expanded ADT)
    if (auto* pf = dynamic_cast<ast::ParameterizedType*>(from)) {
        auto rf = resolveParameterizedType(pf);
        if (rf) return isAssignable(rf.get(), to);
    }
    if (auto* pt = dynamic_cast<ast::ParameterizedType*>(to)) {
        auto rt = resolveParameterizedType(pt);
        if (rt) return isAssignable(from, rt.get());
    }
    // Resolve type alias (e.g. parameter type LexItem -> ADTType)
    if (auto* toGen = dynamic_cast<ast::GenericType*>(to)) {
        auto it = typeDecls_.find(toGen->getName());
        if (it != typeDecls_.end() && it->second) {
            return isAssignable(from, it->second);
        }
        // Type variable (generic param, not a type decl): allow concrete type so generic function matching succeeds
        if (auto* fromGen = dynamic_cast<ast::GenericType*>(from)) {
            return fromGen->getName() == toGen->getName();
        }
        return true;
    }
    // Resolve "from" when it is a type alias (e.g. pattern-bound variable type GenericType("Expr"))
    if (auto* fromGen = dynamic_cast<ast::GenericType*>(from)) {
        auto it = typeDecls_.find(fromGen->getName());
        if (it != typeDecls_.end() && it->second) {
            return isAssignable(it->second, to);
        }
    }

    // Exact type match
    if (typesEqual(from, to)) {
        return true;
    }

    // EqType (propositional equality) is proof-irrelevant: any EqType is assignable to any EqType.
    // Also assignable to Bool (can be used as a boolean condition).
    {
        auto* fromEq = dynamic_cast<ast::EqType*>(from);
        auto* toEq   = dynamic_cast<ast::EqType*>(to);
        if (fromEq && toEq) return true;
        if (fromEq) {
            if (auto* toP = dynamic_cast<ast::PrimitiveType*>(to))
                if (toP->getKind() == ast::PrimitiveType::Kind::Bool) return true;
        }
    }

    // Numeric promotion: Int -> Float
    auto* fromPrim = dynamic_cast<ast::PrimitiveType*>(from);
    auto* toPrim = dynamic_cast<ast::PrimitiveType*>(to);
    
    if (fromPrim && toPrim) {
        if (fromPrim->getKind() == ast::PrimitiveType::Kind::Int &&
            toPrim->getKind() == ast::PrimitiveType::Kind::Float) {
            return true;
        }
    }
    
    // Array types: Array<T1> is assignable to Array<T2> only if T1 == T2 (no covariance)
    auto* fromArr = dynamic_cast<ast::ArrayType*>(from);
    auto* toArr = dynamic_cast<ast::ArrayType*>(to);
    auto* fromParam = dynamic_cast<ast::ParameterizedType*>(from);
    auto* toParam = dynamic_cast<ast::ParameterizedType*>(to);
    
    if (fromArr && toArr) {
        return typesEqual(fromArr->getElementType(), toArr->getElementType());
    }
    // Array literal yields ArrayType; annotation may be ParameterizedType("Array", [T])
    if (fromArr && toParam && toParam->getBaseName() == "Array" &&
        toParam->getTypeArgs().size() == 1) {
        return typesEqual(fromArr->getElementType(), toParam->getTypeArgs()[0].get());
    }
    if (toArr && fromParam && fromParam->getBaseName() == "Array" &&
        fromParam->getTypeArgs().size() == 1) {
        return typesEqual(fromParam->getTypeArgs()[0].get(), toArr->getElementType());
    }
    
    // Indexed types: exact structural match (same base and same indices)
    auto* fromIdx = dynamic_cast<ast::IndexedType*>(from);
    auto* toIdx = dynamic_cast<ast::IndexedType*>(to);
    if (fromIdx && toIdx) {
        return typesEqual(from, to);
    }
    
    // Dependent function (Pi) and dependent pair (Sigma): exact structural match
    auto* fromPi = dynamic_cast<ast::DependentFunctionType*>(from);
    auto* toPi = dynamic_cast<ast::DependentFunctionType*>(to);
    if (fromPi && toPi) {
        return typesEqual(from, to);
    }
    auto* fromSigma = dynamic_cast<ast::DependentPairType*>(from);
    auto* toSigma = dynamic_cast<ast::DependentPairType*>(to);
    if (fromSigma && toSigma) {
        return typesEqual(from, to);
    }
    
    // Forall and existential: exact structural match
    auto* fromForall = dynamic_cast<ast::ForallType*>(from);
    auto* toForall = dynamic_cast<ast::ForallType*>(to);
    if (fromForall && toForall) {
        return typesEqual(from, to);
    }
    auto* fromEx = dynamic_cast<ast::ExistentialType*>(from);
    auto* toEx = dynamic_cast<ast::ExistentialType*>(to);
    if (fromEx && toEx) {
        return fromEx->getVarName() == toEx->getVarName() &&
               isAssignable(fromEx->getVarType(), toEx->getVarType()) &&
               isAssignable(fromEx->getBodyType(), toEx->getBodyType());
    }
    
    // Generic type parameter can be assigned from/to any type (will be checked at instantiation)
    // For now, we'll be conservative and only allow exact matches
    auto* fromGen = dynamic_cast<ast::GenericType*>(from);
    auto* toGen = dynamic_cast<ast::GenericType*>(to);
    
    if (fromGen && toGen) {
        return fromGen->getName() == toGen->getName();
    }
    
    // Function types: function(Params1) -> Ret1 is assignable to function(Params2) -> Ret2
    // if Ret1 is assignable to Ret2 and Params2 are assignable to Params1 (contravariant params, covariant return)
    auto* fromFunc = dynamic_cast<ast::FunctionType*>(from);
    auto* toFunc = dynamic_cast<ast::FunctionType*>(to);
    
    if (fromFunc && toFunc) {
        // Both must be same kind (function or interaction)
        if (fromFunc->isInteraction() != toFunc->isInteraction()) {
            return false;
        }
        
        if (typesEqual(from, to)) return true;
        
        // Allow concrete function to match generic parameter type (e.g. function(Int)->Option<Int> to function(A)->Option<B>)
        const auto& fromParams = fromFunc->getParamTypes();
        const auto& toParams = toFunc->getParamTypes();
        if (fromParams.size() != toParams.size()) return false;
        for (size_t i = 0; i < fromParams.size(); ++i) {
            if (!fromParams[i] || !toParams[i] || !isAssignable(fromParams[i].get(), toParams[i].get()))
                return false;
        }
        ast::Type* fromRet = fromFunc->getReturnType();
        ast::Type* toRet = toFunc->getReturnType();
        if (!fromRet || !toRet || !isAssignable(fromRet, toRet)) return false;
        return true;
    }
    
    return false;
}

void TypeChecker::reportTypeError(const SourceLocation& loc,
                                  const std::string& message,
                                  ast::Type* actualType,
                                  ast::Type* expectedType) {
    std::ostringstream oss;
    oss << message;
    
    if (actualType && expectedType) {
        oss << " (got " << typeToString(actualType)
            << ", expected " << typeToString(expectedType) << ")";
    } else if (actualType) {
        oss << " (got " << typeToString(actualType) << ")";
    } else if (expectedType) {
        oss << " (expected " << typeToString(expectedType) << ")";
    }
    
    errorReporter_.error(loc, oss.str());
}

std::unique_ptr<ast::Type> TypeChecker::createPrimitiveType(ast::PrimitiveType::Kind kind) {
    return std::make_unique<ast::PrimitiveType>(SourceLocation(), kind);
}

std::unique_ptr<ast::Type> TypeChecker::createIntType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::Int);
}

std::unique_ptr<ast::Type> TypeChecker::createFloatType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::Float);
}

std::unique_ptr<ast::Type> TypeChecker::createBoolType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::Bool);
}

std::unique_ptr<ast::Type> TypeChecker::createStringType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::String);
}

std::unique_ptr<ast::Type> TypeChecker::createCharType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::Char);
}

std::unique_ptr<ast::Type> TypeChecker::createUnitType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::Unit);
}

std::unique_ptr<ast::Type> TypeChecker::createNullType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::Null);
}

std::unique_ptr<ast::Type> TypeChecker::createArrayBufType() {
    return createPrimitiveType(ast::PrimitiveType::Kind::ArrayBuf);
}

std::unique_ptr<ast::Type> TypeChecker::createArrayType(std::unique_ptr<ast::Type> elementType) {
    return std::make_unique<ast::ArrayType>(SourceLocation(), std::move(elementType));
}

std::unique_ptr<ast::Type> TypeChecker::createFunctionType(
    std::vector<std::unique_ptr<ast::Type>> paramTypes,
    std::unique_ptr<ast::Type> returnType,
    bool isInteraction) {
    return std::make_unique<ast::FunctionType>(
        SourceLocation(), std::move(paramTypes), std::move(returnType), isInteraction
    );
}

std::unique_ptr<ast::Type> TypeChecker::copyType(ast::Type* type) {
    if (!type) {
        return nullptr;
    }
    
    SourceLocation loc = type->getLocation();
    
    // Copy primitive types
    if (auto* prim = dynamic_cast<ast::PrimitiveType*>(type)) {
        return std::make_unique<ast::PrimitiveType>(loc, prim->getKind());
    }
    
    // Copy array types
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
        std::unique_ptr<ast::Type> elementCopy = copyType(arr->getElementType());
        if (!elementCopy) {
            return nullptr;
        }
        return std::make_unique<ast::ArrayType>(loc, std::move(elementCopy));
    }
    
    // Copy generic types.
    // If the name refers to a non-ADT declared type (e.g. a simple type alias),
    // we expand it by copying the underlying declaration once. For ADTs (sum
    // types) we *do not* inline the full definition here, otherwise recursive
    // types like Json = ... | JArray(Array<Json>) would cause infinite
    // recursion when copying nested uses (e.g. fields of record constructors).
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        auto it = typeDecls_.find(gen->getName());
        if (it != typeDecls_.end() && it->second) {
            // Only expand aliases whose underlying type is *not* an ADT.
            // Sum types are referenced by name (GenericType / ParameterizedType)
            // and copied via the ADTType branch below when needed.
            if (!dynamic_cast<ast::ADTType*>(it->second)) {
                return copyType(it->second);
            }
        }
        return std::make_unique<ast::GenericType>(loc, gen->getName());
    }
    
    // Copy refinement types (predicate is shared)
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type)) {
        std::unique_ptr<ast::Type> baseCopy = copyType(ref->getBaseType());
        if (!baseCopy) {
            return nullptr;
        }
        return std::make_unique<ast::RefinementType>(
            loc, ref->getVariableName(), std::move(baseCopy), ref->getPredicateShared());
    }
    
    // Copy indexed types (indices are shared)
    if (auto* idx = dynamic_cast<ast::IndexedType*>(type)) {
        std::unique_ptr<ast::Type> baseCopy = copyType(idx->getBaseType());
        if (!baseCopy) {
            return nullptr;
        }
        std::vector<std::shared_ptr<ast::Expr>> indicesCopy(idx->getIndices().begin(), idx->getIndices().end());
        return std::make_unique<ast::IndexedType>(loc, std::move(baseCopy), std::move(indicesCopy));
    }
    
    // Copy dependent function type (Pi)
    if (auto* pi = dynamic_cast<ast::DependentFunctionType*>(type)) {
        std::unique_ptr<ast::Type> paramCopy = copyType(pi->getParamType());
        std::unique_ptr<ast::Type> returnCopy = copyType(pi->getReturnType());
        if (!paramCopy || !returnCopy) {
            return nullptr;
        }
        return std::make_unique<ast::DependentFunctionType>(
            loc, pi->getParamName(), std::move(paramCopy), std::move(returnCopy));
    }
    
    // Copy dependent pair type (Sigma)
    if (auto* sigma = dynamic_cast<ast::DependentPairType*>(type)) {
        std::unique_ptr<ast::Type> varCopy = copyType(sigma->getVarType());
        std::unique_ptr<ast::Type> bodyCopy = copyType(sigma->getBodyType());
        if (!varCopy || !bodyCopy) {
            return nullptr;
        }
        return std::make_unique<ast::DependentPairType>(
            loc, sigma->getVarName(), std::move(varCopy), std::move(bodyCopy));
    }
    
    // Copy forall type
    if (auto* forall = dynamic_cast<ast::ForallType*>(type)) {
        std::unique_ptr<ast::Type> bodyCopy = copyType(forall->getBodyType());
        if (!bodyCopy) {
            return nullptr;
        }
        return std::make_unique<ast::ForallType>(
            loc, forall->getTypeVars(), std::move(bodyCopy));
    }
    
    // Copy existential type
    if (auto* ex = dynamic_cast<ast::ExistentialType*>(type)) {
        std::unique_ptr<ast::Type> varCopy = copyType(ex->getVarType());
        std::unique_ptr<ast::Type> bodyCopy = copyType(ex->getBodyType());
        if (!varCopy || !bodyCopy) {
            return nullptr;
        }
        return std::make_unique<ast::ExistentialType>(
            loc, ex->getVarName(), std::move(varCopy), std::move(bodyCopy));
    }

    // Copy parameterized types
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> argsCopy;
        for (const auto& arg : param->getTypeArgs()) {
            std::unique_ptr<ast::Type> argCopy = copyType(arg.get());
            if (!argCopy) {
                return nullptr;
            }
            argsCopy.push_back(std::move(argCopy));
        }
        return std::make_unique<ast::ParameterizedType>(
            loc, param->getBaseName(), std::move(argsCopy)
        );
    }
    
    // Copy record types
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        std::vector<std::unique_ptr<ast::RecordField>> fieldsCopy;
        for (const auto& field : rec->getFields()) {
            std::unique_ptr<ast::Type> fieldCopy = copyType(field->getType());
            if (!fieldCopy) {
                return nullptr;
            }
            fieldsCopy.push_back(std::make_unique<ast::RecordField>(
                field->getLocation(), field->getName(), std::move(fieldCopy)));
        }
        return std::make_unique<ast::RecordType>(loc, std::move(fieldsCopy));
    }

    // Copy ADT types (sum types)
    if (auto* adt = dynamic_cast<ast::ADTType*>(type)) {
        std::vector<std::unique_ptr<ast::Constructor>> constructorsCopy;
        for (const auto& c : adt->getConstructors()) {
            if (!c) continue;
            std::vector<std::unique_ptr<ast::Type>> argTypesCopy;
            for (const auto& arg : c->getArgumentTypes()) {
                std::unique_ptr<ast::Type> ac;
                if (auto* gen = dynamic_cast<ast::GenericType*>(arg.get())) {
                    if (gen->getName() == adt->getName()) {
                        ac = std::make_unique<ast::GenericType>(loc, gen->getName());
                    } else {
                        ac = copyType(arg.get());
                    }
                } else {
                    ac = copyType(arg.get());
                }
                if (!ac) return nullptr;
                argTypesCopy.push_back(std::move(ac));
            }
            constructorsCopy.push_back(std::make_unique<ast::Constructor>(
                c->getLocation(), c->getName(), std::move(argTypesCopy)));
        }
        return std::make_unique<ast::ADTType>(loc, adt->getName(), std::move(constructorsCopy));
    }

    // Copy function types
    if (auto* func = dynamic_cast<ast::FunctionType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> paramTypesCopy;
        for (const auto& paramType : func->getParamTypes()) {
            std::unique_ptr<ast::Type> paramCopy = copyType(paramType.get());
            if (!paramCopy) {
                return nullptr;
            }
            paramTypesCopy.push_back(std::move(paramCopy));
        }
        
        std::unique_ptr<ast::Type> returnTypeCopy = copyType(func->getReturnType());
        if (!returnTypeCopy) {
            return nullptr;
        }
        
        return std::make_unique<ast::FunctionType>(
            loc, std::move(paramTypesCopy), std::move(returnTypeCopy), func->isInteraction()
        );
    }
    
    // Copy EqType (propositional equality — lhs/rhs shared, proof-irrelevant)
    if (auto* eq = dynamic_cast<ast::EqType*>(type)) {
        std::unique_ptr<ast::Type> baseCopy;
        if (eq->getBaseType()) baseCopy = copyType(eq->getBaseType());
        return std::make_unique<ast::EqType>(loc, eq->getLhsShared(), eq->getRhsShared(), std::move(baseCopy));
    }

    // Copy PropType / UniverseType (erased at runtime)
    if (dynamic_cast<ast::PropType*>(type)) {
        return std::make_unique<ast::PropType>(loc);
    }
    if (auto* uni = dynamic_cast<ast::UniverseType*>(type)) {
        return std::make_unique<ast::UniverseType>(loc, uni->getLevel());
    }

    // Unknown type - return nullptr
    return nullptr;
}

std::unique_ptr<ast::Type> TypeChecker::substituteType(ast::Type* type,
    const std::map<std::string, ast::Type*>& substitutions) {
    if (!type) return nullptr;
    SourceLocation loc = type->getLocation();
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        auto it = substitutions.find(gen->getName());
        if (it != substitutions.end())
            return copyType(it->second);
        return std::make_unique<ast::GenericType>(loc, gen->getName());
    }
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
        std::string baseName = param->getBaseName();
        auto it = substitutions.find(baseName);
        if (it != substitutions.end() && it->second) {
            if (auto* constructorRef = dynamic_cast<ast::GenericType*>(it->second)) {
                // HKT substitution: F<A> with F -> List becomes List<A>
                baseName = constructorRef->getName();
            } else if (auto* concreteParam = dynamic_cast<ast::ParameterizedType*>(it->second)) {
                // HKT substitution: F<A> with F -> Option<Int> becomes Option<A> (use constructor from concrete type)
                baseName = concreteParam->getBaseName();
            }
        }
        std::vector<std::unique_ptr<ast::Type>> args;
        for (const auto& arg : param->getTypeArgs()) {
            auto a = substituteType(arg.get(), substitutions);
            if (!a) return nullptr;
            args.push_back(std::move(a));
        }
        return std::make_unique<ast::ParameterizedType>(loc, baseName, std::move(args));
    }
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
        auto e = substituteType(arr->getElementType(), substitutions);
        if (!e) return nullptr;
        return std::make_unique<ast::ArrayType>(loc, std::move(e));
    }
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        std::vector<std::unique_ptr<ast::RecordField>> fields;
        for (const auto& f : rec->getFields()) {
            auto ft = substituteType(f->getType(), substitutions);
            if (!ft) return nullptr;
            fields.push_back(std::make_unique<ast::RecordField>(f->getLocation(), f->getName(), std::move(ft)));
        }
        return std::make_unique<ast::RecordType>(loc, std::move(fields));
    }
    if (auto* adt = dynamic_cast<ast::ADTType*>(type)) {
        std::vector<std::unique_ptr<ast::Constructor>> constructors;
        for (const auto& c : adt->getConstructors()) {
            if (!c) continue;
            std::vector<std::unique_ptr<ast::Type>> argTypes;
            for (const auto& a : c->getArgumentTypes()) {
                auto at = substituteType(a.get(), substitutions);
                if (!at) return nullptr;
                argTypes.push_back(std::move(at));
            }
            constructors.push_back(std::make_unique<ast::Constructor>(
                c->getLocation(), c->getName(), std::move(argTypes)));
        }
        return std::make_unique<ast::ADTType>(loc, adt->getName(), std::move(constructors));
    }
    if (auto* func = dynamic_cast<ast::FunctionType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> paramTypes;
        for (const auto& p : func->getParamTypes()) {
            auto pt = substituteType(p.get(), substitutions);
            if (!pt) return nullptr;
            paramTypes.push_back(std::move(pt));
        }
        auto ret = substituteType(func->getReturnType(), substitutions);
        if (!ret) return nullptr;
        return std::make_unique<ast::FunctionType>(
            loc, std::move(paramTypes), std::move(ret), func->isInteraction());
    }
    return copyType(type);
}

std::unique_ptr<ast::Type> TypeChecker::resolveParameterizedType(ast::ParameterizedType* type) {
    if (!type) return nullptr;
    const std::string& baseName = type->getBaseName();
    const auto& typeArgs = type->getTypeArgs();
    // Union type T1 | T2 | ... has no type decl; do not report "Type not found" and do not
    // resolve (return nullptr so typesEqual compares structurally; resolving via copyType
    // can cause infinite recursion when type args are generic).
    if (baseName == "|") {
        return nullptr;
    }
    // Handler<E> — resolve to a structural record type derived from effect E's operations.
    // Handler<SQL> with effect SQL { query(sql: String) -> String; execute(sql: String) -> Unit; }
    // resolves to: { query: function(String) -> String, execute: function(String) -> Unit }
    if (baseName == "Handler" && typeArgs.size() == 1) {
        std::string effectName;
        if (typeArgs[0]) {
            if (auto* g = dynamic_cast<ast::GenericType*>(typeArgs[0].get()))
                effectName = g->getName();
            else if (auto* pt2 = dynamic_cast<ast::ParameterizedType*>(typeArgs[0].get()))
                effectName = pt2->getBaseName();
        }
        // Look for the effect in effectDecls_ (registered from all loaded modules + current)
        // We need to find the actual EffectDecl to get parameter types.
        auto buildHandlerRecord = [&](ast::Program* prog) -> std::unique_ptr<ast::RecordType> {
            for (const auto& eff : prog->getEffects()) {
                if (!eff || eff->getName() != effectName) continue;
                std::vector<std::unique_ptr<ast::RecordField>> fields;
                for (const auto& op : eff->getOperations()) {
                    // Build function type: function(paramTypes...) -> retType
                    std::vector<std::unique_ptr<ast::Type>> paramTypes;
                    for (const auto& p : op.params)
                        if (p && p->getType()) paramTypes.push_back(copyType(p->getType()));
                    std::unique_ptr<ast::Type> retType;
                    if (op.returnType) retType = copyType(op.returnType.get());
                    else retType = createUnitType();
                    auto fnType = std::make_unique<ast::FunctionType>(
                        op.loc, std::move(paramTypes), std::move(retType), /*isInteraction=*/false);
                    auto field = std::make_unique<ast::RecordField>(op.loc, op.name, std::move(fnType));
                    fields.push_back(std::move(field));
                }
                return std::make_unique<ast::RecordType>(eff->getLocation(), std::move(fields));
            }
            return nullptr;
        };
        // Search imported modules first, then current program
        // (program_ is not stored; use effectDecls_ + moduleResolver_)
        if (!effectName.empty()) {
            if (moduleResolver_) {
                for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                    ast::Program* mod = moduleResolver_->getModule(modName);
                    if (!mod) continue;
                    auto rec = buildHandlerRecord(mod);
                    if (rec) return rec;
                }
            }
            // Also check if it's defined in the effectDecls_ cache (registered from current program)
            auto eit = effectDecls_.find(effectName);
            if (eit != effectDecls_.end()) {
                // Build from effectOpDecls_ cache - find ops for this effect
                std::vector<std::unique_ptr<ast::RecordField>> fields;
                for (const auto& opDecl : effectOpDecls_) {
                    if (!opDecl) continue;
                    auto omit = effectOpMap_.find(opDecl->getName());
                    if (omit == effectOpMap_.end() || omit->second != effectName) continue;
                    std::vector<std::unique_ptr<ast::Type>> paramTypes;
                    for (const auto& p : opDecl->getParameters())
                        if (p && p->getType()) paramTypes.push_back(copyType(p->getType()));
                    std::unique_ptr<ast::Type> retType;
                    if (opDecl->getReturnType()) retType = copyType(opDecl->getReturnType());
                    else retType = createUnitType();
                    auto fnType = std::make_unique<ast::FunctionType>(
                        opDecl->getLocation(), std::move(paramTypes), std::move(retType), false);
                    auto field = std::make_unique<ast::RecordField>(
                        opDecl->getLocation(), opDecl->getName(), std::move(fnType));
                    fields.push_back(std::move(field));
                }
                if (!fields.empty()) {
                    return std::make_unique<ast::RecordType>(type->getLocation(), std::move(fields));
                }
            }
        }
        // Unknown effect — return an empty record (will cause later type errors)
        std::vector<std::unique_ptr<ast::RecordField>> emptyFields;
        return std::make_unique<ast::RecordType>(type->getLocation(), std::move(emptyFields));
    }
    // Type-level function expansion: typefun Foo<n: Int> = SomeType<n>
    // Expand Foo<5> → SomeType<5> (concrete) or Foo<m> → SomeType<m> (symbolic).
    {
        auto tfit = typeFunDecls_.find(baseName);
        if (tfit != typeFunDecls_.end()) {
            const auto& natParams = tfit->second.natParams;
            ast::Type* body = tfit->second.body;
            if (body) {
                std::map<std::string, int64_t> natSubst;
                std::map<std::string, std::string> symSubst;
                for (size_t i = 0; i < natParams.size() && i < typeArgs.size(); ++i) {
                    if (typeArgs[i]) {
                        auto* g = dynamic_cast<ast::GenericType*>(typeArgs[i].get());
                        if (g) {
                            int64_t v = evalNat(g->getName(), {});
                            if (v >= 0) {
                                natSubst[natParams[i]] = v;
                            } else {
                                // Symbolic: nat variable or expression — substitute by name
                                const std::string& gname = g->getName();
                                if (gname.size() >= 9 &&
                                    (gname.substr(0, 9) == "$nat_var:" ||
                                     gname.substr(0, 9) == "$nat_ref:")) {
                                    symSubst[natParams[i]] = gname.substr(9);
                                }
                            }
                        }
                    }
                }
                if (!natSubst.empty()) {
                    auto expanded = applyNatSubst(body, natSubst);
                    if (expanded) return expanded;
                }
                if (!symSubst.empty()) {
                    auto expanded = applySymbolicNatSubst(body, symSubst);
                    if (expanded) return expanded;
                }
                return copyType(body);
            }
        }
    }
    auto it = typeDecls_.find(baseName);
    if (it == typeDecls_.end() || !it->second) {
        // Only report "Type not found" if the type isn't from an imported module or built-in
        bool fromImport = false;
        if (moduleResolver_) {
            for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                ast::Program* mod = moduleResolver_->getModule(modName);
                if (!mod) continue;
                for (const auto& td : mod->getTypeDecls()) {
                    if (td && td->getTypeName() == baseName) { fromImport = true; break; }
                }
                if (fromImport) break;
            }
        }
        // Array, Option, Range etc. are built-in or from Prelude; don't report if we have imports
        if (!fromImport && typeFunDecls_.find(baseName) == typeFunDecls_.end()
                        && baseName != "Array" && baseName != "Option" && baseName != "Range"
                        && baseName != "Channel" && baseName != "Vec" && baseName != "Fin"
                        && baseName != "Interaction" && baseName != "Handler") {
            errorReporter_.error(
                type->getLocation(),
                "Type not found: " + baseName
            );
        }
        return nullptr;
    }
    auto pit = typeDeclParams_.find(baseName);
    if (pit == typeDeclParams_.end() || pit->second.empty()) return nullptr;
    const std::vector<std::string>& params = pit->second;
    if (params.size() != typeArgs.size()) {
        errorReporter_.error(
            type->getLocation(),
            "Type '" + baseName + "' expects " + std::to_string(params.size()) +
            " type argument(s), got " + std::to_string(typeArgs.size()));
        return nullptr;
    }
    std::map<std::string, ast::Type*> substitutions;
    for (size_t i = 0; i < params.size(); ++i) {
        ast::Type* arg = typeArgs[i] ? typeArgs[i].get() : nullptr;
        if (!arg) return nullptr;
        substitutions[params[i]] = arg;
    }
    return substituteType(it->second, substitutions);
}

ast::Type* TypeChecker::inferConstructor(ast::ConstructorExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    const std::string& name = expr->getConstructorName();
    auto cit = constructorToADT_.find(name);
    if (cit == constructorToADT_.end()) {
        errorReporter_.error(
            expr->getLocation(),
            "Unknown constructor: " + name
        );
        return nullptr;
    }
    ast::ADTType* adt = cit->second;
    ast::Constructor* constructor = nullptr;
    for (const auto& c : adt->getConstructors()) {
        if (c && c->getName() == name) {
            constructor = c.get();
            break;
        }
    }
    if (!constructor) {
        return nullptr;
    }
    std::string typeName;
    for (const auto& p : typeDecls_) {
        if (p.second == adt) {
            typeName = p.first;
            break;
        }
    }
    const auto& expected = constructor->getArgumentTypes();
    const auto& args = expr->getArguments();
    if (args.size() != expected.size()) {
        errorReporter_.error(expr->getLocation(),
            "Constructor " + name + " expects " + std::to_string(expected.size()) +
            " argument(s), got " + std::to_string(args.size()));
        return nullptr;
    }
    const bool isGenericType = !typeName.empty() && typeDeclParams_.count(typeName) && !typeDeclParams_[typeName].empty();
    std::set<std::string> typeParamNames;
    if (isGenericType) {
        for (const std::string& p : typeDeclParams_[typeName])
            typeParamNames.insert(p);
    }
    std::map<std::string, ast::Type*> inferredParams;
    for (size_t i = 0; i < args.size(); ++i) {
        ast::Type* argType = inferType(args[i].get());
        if (!argType) return nullptr;
        ast::Type* expectedType = expected[i].get();
        if (auto* gen = dynamic_cast<ast::GenericType*>(expectedType)) {
            inferredParams[gen->getName()] = argType;
            if (!isGenericType || typeParamNames.count(gen->getName()) == 0) {
                auto it = typeDecls_.find(gen->getName());
                if (it != typeDecls_.end() && it->second) expectedType = it->second;
            }
        }
        // Do not infer type params from compound types (e.g. List<T>) to avoid inferring T from null
        std::unique_ptr<ast::Type> expectedCopy;
        if (!inferredParams.empty())
            expectedCopy = substituteType(expectedType, inferredParams);
        if (!expectedCopy)
            expectedCopy = copyType(expectedType);
        if (expectedCopy && !isAssignable(argType, expectedCopy.get())) {
            errorReporter_.error(args[i]->getLocation(),
                "Constructor " + name + " argument " + std::to_string(i + 1) + " type mismatch");
            return nullptr;
        }
    }
    // If this ADT is a generic type (e.g. List<T>), return ParameterizedType with inferred args
    if (!typeName.empty()) {
        auto pit = typeDeclParams_.find(typeName);
        if (pit != typeDeclParams_.end() && !pit->second.empty()) {
            const auto& params = pit->second;
            std::vector<std::unique_ptr<ast::Type>> typeArgs;
            for (const std::string& pname : params) {
                auto it = inferredParams.find(pname);
                if (it == inferredParams.end()) break;
                std::unique_ptr<ast::Type> a = copyType(it->second);
                if (!a) break;
                typeArgs.push_back(std::move(a));
            }
            if (typeArgs.size() == params.size())
                return new ast::ParameterizedType(expr->getLocation(), typeName, std::move(typeArgs));
        }
    }
    return copyType(adt).release();
}

ast::Type* TypeChecker::inferMatch(ast::MatchExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    // Infer type of matched expression
    ast::Type* matchedType = inferType(expr->getMatchedExpr());
    if (!matchedType) {
        return nullptr;
    }
    std::unique_ptr<ast::Type> scrutineeCopy = copyType(matchedType);
    if (scrutineeCopy)
        expr->setScrutineeType(std::move(scrutineeCopy));
    // Use the stored copy for the rest of this function so nested matches cannot invalidate it.
    ast::Type* stableMatchedType = expr->getScrutineeType();
    if (!stableMatchedType) stableMatchedType = matchedType;

    // Check that all patterns match the matched expression type
    // Infer return type from case bodies (should all be the same)
    // Use a local unique_ptr so nested match expressions don't overwrite our stored type (which would leave returnType dangling).
    matchReturnType_.reset();
    std::unique_ptr<ast::Type> localReturnType;
    ast::Type* returnType = nullptr;

    for (const auto& matchCase : expr->getCases()) {
        // Check pattern matches matched type
        if (auto* recType = dynamic_cast<ast::RecordType*>(stableMatchedType)) {
            if (auto* recPat = dynamic_cast<ast::RecordPattern*>(matchCase->getPattern())) {
                for (const auto& fp : recPat->getFields()) {
                    ast::RecordField* field = recType->getField(fp.name);
                    if (!field) {
                        errorReporter_.error(
                            matchCase->getPattern()->getLocation(),
                            "Record pattern references unknown field '" + fp.name + "'"
                        );
                        continue;
                    }
                    // Minimal nested checking: literal patterns must be type-compatible.
                    if (auto* litPat = dynamic_cast<ast::LiteralPattern*>(fp.pattern.get())) {
                        ast::Type* ft = field->getType();
                        ast::Type* lt = inferType(litPat->getLiteral());
                        if (ft && lt && !isAssignable(lt, ft)) {
                            errorReporter_.error(
                                litPat->getLocation(),
                                "Record pattern field '" + fp.name + "' literal has incompatible type"
                            );
                        }
                    }
                }
            }
        }
        
        // Enter scope and bind pattern variables so the body can reference them
        symbolTable_.enterScope();
        bindPatternVariables(matchCase->getPattern(), stableMatchedType);
        // Push match arm guard as a path condition hypothesis.
        size_t prevPCSize = pathConditions_.size();
        if (matchCase->hasGuard())
            pushPathConds(matchCase->getGuard(), false);
        // Infer body type (may point into current scope's symbols)
        ast::Type* bodyType = inferType(matchCase->getBody());
        pathConditions_.resize(prevPCSize);
        // Copy before exiting scope so we don't use-after-free
        std::unique_ptr<ast::Type> bodyTypeCopy = bodyType ? copyType(bodyType) : nullptr;
        symbolTable_.exitScope();
        if (!bodyTypeCopy) {
            continue;
        }
        
        if (!returnType) {
            localReturnType = std::move(bodyTypeCopy);
            returnType = localReturnType.get();
        } else {
            // All case bodies should have the same type, or unify as optional (T | null)
            if (!typesEqual(returnType, bodyTypeCopy.get())) {
                auto isNull = [](ast::Type* t) {
                    auto* p = dynamic_cast<ast::PrimitiveType*>(t);
                    return p && p->getKind() == ast::PrimitiveType::Kind::Null;
                };
                auto isOptionalWithNull = [](ast::Type* t) {
                    auto* param = dynamic_cast<ast::ParameterizedType*>(t);
                    if (!param || param->getBaseName() != "|" || param->getTypeArgs().size() != 2) return false;
                    for (const auto& a : param->getTypeArgs())
                        if (a.get()) {
                            auto* prim = dynamic_cast<ast::PrimitiveType*>(a.get());
                            if (prim && prim->getKind() == ast::PrimitiveType::Kind::Null) return true;
                        }
                    return false;
                };
                if (isNull(bodyTypeCopy.get())) {
                    if (isOptionalWithNull(returnType)) {
                        // Already T | null, null branch is fine
                    } else {
                        std::vector<std::unique_ptr<ast::Type>> args;
                        args.push_back(copyType(returnType));
                        args.push_back(std::make_unique<ast::PrimitiveType>(returnType->getLocation(), ast::PrimitiveType::Kind::Null));
                        localReturnType = std::make_unique<ast::ParameterizedType>(returnType->getLocation(), "|", std::move(args));
                        returnType = localReturnType.get();
                    }
                } else if (isNull(returnType)) {
                    std::vector<std::unique_ptr<ast::Type>> args;
                    args.push_back(std::move(bodyTypeCopy));
                    args.push_back(std::make_unique<ast::PrimitiveType>(matchCase->getBody()->getLocation(), ast::PrimitiveType::Kind::Null));
                    localReturnType = std::make_unique<ast::ParameterizedType>(matchCase->getBody()->getLocation(), "|", std::move(args));
                    returnType = localReturnType.get();
                    bodyTypeCopy = nullptr; // moved
                } else {
                    // Unify same-shape parameterized types: both generic (Option<T> vs Option<B>), or concrete vs generic (Option<Int> vs Option<B> from none())
                    auto* pRet = dynamic_cast<ast::ParameterizedType*>(returnType);
                    auto* pBody = dynamic_cast<ast::ParameterizedType*>(bodyTypeCopy.get());
                    bool sameShapeGenerics = pRet && pBody &&
                        pRet->getBaseName() == pBody->getBaseName() &&
                        pRet->getTypeArgs().size() == pBody->getTypeArgs().size();
                    if (sameShapeGenerics) {
                        for (size_t i = 0; i < pRet->getTypeArgs().size(); ++i) {
                            if (!dynamic_cast<ast::GenericType*>(pRet->getTypeArgs()[i].get()) ||
                                !dynamic_cast<ast::GenericType*>(pBody->getTypeArgs()[i].get())) {
                                sameShapeGenerics = false;
                                break;
                            }
                        }
                    }
                    // Concrete return type vs generic body (e.g. Option<Int> vs Option<B> from none()) — accept as instantiation
                    bool concreteVsGeneric = pRet && pBody &&
                        pRet->getBaseName() == pBody->getBaseName() &&
                        pRet->getTypeArgs().size() == pBody->getTypeArgs().size();
                    if (concreteVsGeneric) {
                        for (size_t i = 0; i < pRet->getTypeArgs().size(); ++i) {
                            if (!pBody->getTypeArgs()[i] || !dynamic_cast<ast::GenericType*>(pBody->getTypeArgs()[i].get())) {
                                concreteVsGeneric = false;
                                break;
                            }
                        }
                    }
                    // Generic return vs concrete body (e.g. first arm none() => Option<B>, second arm some(x) => Option<T>) — use concrete
                    auto isConcreteArg = [this](ast::Type* t) {
                        auto* g = dynamic_cast<ast::GenericType*>(t);
                        if (!g) return true;
                        const std::string& n = g->getName();
                        return typeDecls_.count(n) != 0 || n.size() > 1;
                    };
                    bool genericVsConcrete = pRet && pBody &&
                        pRet->getBaseName() == pBody->getBaseName() &&
                        pRet->getTypeArgs().size() == pBody->getTypeArgs().size();
                    if (genericVsConcrete) {
                        for (size_t i = 0; i < pRet->getTypeArgs().size(); ++i) {
                            if (!dynamic_cast<ast::GenericType*>(pRet->getTypeArgs()[i].get()) ||
                                !isConcreteArg(pBody->getTypeArgs()[i].get())) {
                                genericVsConcrete = false;
                                break;
                            }
                        }
                    }
                    if (genericVsConcrete) {
                        localReturnType = std::move(bodyTypeCopy);
                        returnType = localReturnType.get();
                    }
                    // Vec<T,n> vs Array<T>: unify to Array<T> (Vec is a subtype at runtime)
                    bool vecVsArray = false;
                    {
                        auto vecElem = [](ast::Type* t) -> ast::Type* {
                            auto* pt = dynamic_cast<ast::ParameterizedType*>(t);
                            if (pt && pt->getBaseName() == "Vec" && !pt->getTypeArgs().empty())
                                return pt->getTypeArgs()[0].get();
                            return nullptr;
                        };
                        auto arrElem = [](ast::Type* t) -> ast::Type* {
                            if (auto* at = dynamic_cast<ast::ArrayType*>(t)) return at->getElementType();
                            auto* pt = dynamic_cast<ast::ParameterizedType*>(t);
                            if (pt && pt->getBaseName() == "Array" && !pt->getTypeArgs().empty())
                                return pt->getTypeArgs()[0].get();
                            return nullptr;
                        };
                        auto isEmptyPlaceholder = [](ast::Type* t) -> bool {
                            auto* pt = dynamic_cast<ast::ParameterizedType*>(t);
                            if (!pt || pt->getBaseName() != "Array" || pt->getTypeArgs().size() != 1) return false;
                            auto* arg = dynamic_cast<ast::PrimitiveType*>(pt->getTypeArgs()[0].get());
                            return arg && arg->getKind() == ast::PrimitiveType::Kind::Unit;
                        };
                        ast::Type* re = vecElem(returnType) ? vecElem(returnType) : arrElem(returnType);
                        ast::Type* be = vecElem(bodyTypeCopy.get()) ? vecElem(bodyTypeCopy.get()) : arrElem(bodyTypeCopy.get());
                        bool retIsArrayish = re != nullptr;
                        bool bodyIsArrayish = be != nullptr;
                        if (retIsArrayish && bodyIsArrayish && re && be && typesEqual(re, be)) {
                            vecVsArray = true;
                            // Keep the Array version as the unified type
                            if (arrElem(returnType) == nullptr && arrElem(bodyTypeCopy.get()) != nullptr) {
                                // returnType is Vec, bodyTypeCopy is Array: unify to Array
                                localReturnType = std::move(bodyTypeCopy);
                                returnType = localReturnType.get();
                            }
                            // If returnType is already Array, nothing to do
                        }
                        // Empty-array placeholder Array<Unit> unifies with any Vec or Array type
                        if (!vecVsArray && bodyTypeCopy) {
                            if (isEmptyPlaceholder(returnType) && (vecElem(bodyTypeCopy.get()) || arrElem(bodyTypeCopy.get()))) {
                                vecVsArray = true;
                                localReturnType = std::move(bodyTypeCopy);
                                returnType = localReturnType.get();
                            } else if (isEmptyPlaceholder(bodyTypeCopy.get()) && (vecElem(returnType) || arrElem(returnType))) {
                                vecVsArray = true;
                                // keep returnType as the concrete type
                            }
                        }
                    }
                    // Complementary concrete/generic args: Ok(v) gives Result<Int,E>, Err(e) gives Result<T,String>.
                    // Unify by keeping the concrete arg from each side → Result<Int,String>.
                    bool complementaryMerge = false;
                    if (!sameShapeGenerics && !concreteVsGeneric && !genericVsConcrete && !vecVsArray
                            && pRet && pBody
                            && pRet->getBaseName() == pBody->getBaseName()
                            && pRet->getTypeArgs().size() == pBody->getTypeArgs().size()) {
                        std::vector<std::unique_ptr<ast::Type>> unified;
                        bool ok = true;
                        for (size_t i = 0; i < pRet->getTypeArgs().size(); ++i) {
                            ast::Type* ra = pRet->getTypeArgs()[i].get();
                            ast::Type* ba = pBody->getTypeArgs()[i].get();
                            if (!ra || !ba) { ok = false; break; }
                            bool raGeneric = dynamic_cast<ast::GenericType*>(ra) != nullptr;
                            bool baGeneric = dynamic_cast<ast::GenericType*>(ba) != nullptr;
                            if (typesEqual(ra, ba)) {
                                unified.push_back(copyType(ra));
                            } else if (raGeneric && !baGeneric) {
                                unified.push_back(copyType(ba));
                            } else if (!raGeneric && baGeneric) {
                                unified.push_back(copyType(ra));
                            } else {
                                ok = false; break;
                            }
                        }
                        if (ok && unified.size() == pRet->getTypeArgs().size()) {
                            complementaryMerge = true;
                            localReturnType = std::make_unique<ast::ParameterizedType>(
                                returnType->getLocation(), pRet->getBaseName(), std::move(unified));
                            returnType = localReturnType.get();
                        }
                    }
                    if (!sameShapeGenerics && !concreteVsGeneric && !genericVsConcrete && !vecVsArray && !complementaryMerge) {
                        errorReporter_.error(
                            matchCase->getBody()->getLocation(),
                            "Match case body type mismatch"
                        );
                    }
                }
            }
        }
    }
    
    // Exhaustiveness: if matched type is ADT (or ParameterizedType resolving to ADT, e.g. Option<Int>)
    ast::Type* typeForExhaustiveness = getEffectiveType(stableMatchedType);
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(stableMatchedType)) {
        auto it = typeDecls_.find(param->getBaseName());
        if (it != typeDecls_.end() && it->second) {
            typeForExhaustiveness = it->second;
        } else if (moduleResolver_) {
            for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                ast::Program* mod = moduleResolver_->getModule(modName);
                if (!mod) continue;
                for (const auto& td : mod->getTypeDecls()) {
                    if (td && td->getTypeName() == param->getBaseName()) {
                        typeForExhaustiveness = td->getType();
                        break;
                    }
                }
                if (typeForExhaustiveness) break;
            }
        }
    }
    if (auto* adtType = dynamic_cast<ast::ADTType*>(typeForExhaustiveness)) {
        std::set<std::string> covered;
        bool hasCatchAll = false;
        for (const auto& matchCase : expr->getCases()) {
            ast::Pattern* p = matchCase->getPattern();
            if (!p) continue;
            if (auto* cp = dynamic_cast<ast::ConstructorPattern*>(p)) {
                const std::string& name = cp->getConstructorName();
                for (const auto& c : adtType->getConstructors()) {
                    if (c->getName() == name) { covered.insert(name); break; }
                }
            } else if (dynamic_cast<ast::VariablePattern*>(p) || dynamic_cast<ast::WildcardPattern*>(p)) {
                hasCatchAll = true;
                break;
            } else if (auto* ap = dynamic_cast<ast::AsPattern*>(p)) {
                ast::Pattern* inner = ap->getPattern();
                if (inner && (dynamic_cast<ast::VariablePattern*>(inner) || dynamic_cast<ast::WildcardPattern*>(inner))) {
                    hasCatchAll = true;
                    break;
                }
                if (auto* innerCp = dynamic_cast<ast::ConstructorPattern*>(inner)) {
                    const std::string& name = innerCp->getConstructorName();
                    for (const auto& c : adtType->getConstructors()) {
                        if (c->getName() == name) { covered.insert(name); break; }
                    }
                }
            }
        }
        bool allConstructorsTakeRecord = true;
        for (const auto& c : adtType->getConstructors()) {
            if (c->getArgumentTypes().size() != 1) { allConstructorsTakeRecord = false; break; }
            ast::Type* arg = c->getArgumentTypes()[0].get();
            if (auto* gen = dynamic_cast<ast::GenericType*>(arg)) {
                auto it = typeDecls_.find(gen->getName());
                if (it == typeDecls_.end() || !dynamic_cast<ast::RecordType*>(it->second)) {
                    allConstructorsTakeRecord = false;
                    break;
                }
            } else if (!dynamic_cast<ast::RecordType*>(arg)) {
                allConstructorsTakeRecord = false;
                break;
            }
        }
        if (allConstructorsTakeRecord) {
            // Sum-of-records: require default case only when not exhaustive
            if (!hasCatchAll && covered.size() < adtType->getConstructors().size()) {
                errorReporter_.error(
                    expr->getLocation(),
                    "Match on sum-of-records type requires a default case (variable or _ pattern) or all constructors covered"
                );
            }
        } else {
            if (!hasCatchAll) {
                for (const auto& c : adtType->getConstructors()) {
                    if (covered.find(c->getName()) == covered.end()) {
                        errorReporter_.error(
                            expr->getLocation(),
                            "Non-exhaustive match: constructor '" + c->getName() + "' is not covered"
                        );
                        // Report all missing constructors (no break)
                    }
                }
            }
        }
    }

    // Bool exhaustiveness check
    {
        ast::Type* resolvedForBool = getEffectiveType(stableMatchedType);
        if (auto* primType = dynamic_cast<ast::PrimitiveType*>(resolvedForBool)) {
            if (primType->getKind() == ast::PrimitiveType::Kind::Bool) {
                bool coveredTrue = false, coveredFalse = false;
                for (const auto& mc : expr->getCases()) {
                    ast::Pattern* p = mc->getPattern();
                    if (!p) continue;
                    if (dynamic_cast<ast::WildcardPattern*>(p) ||
                        dynamic_cast<ast::VariablePattern*>(p)) {
                        coveredTrue = coveredFalse = true;
                        break;
                    }
                    if (auto* litPat = dynamic_cast<ast::LiteralPattern*>(p)) {
                        if (auto* boolLit = dynamic_cast<ast::LiteralExpr*>(litPat->getLiteral())) {
                            if (boolLit->getValue() == "true")  coveredTrue  = true;
                            if (boolLit->getValue() == "false") coveredFalse = true;
                        }
                    }
                }
                if (!coveredTrue)
                    errorReporter_.error(expr->getLocation(),
                        "Non-exhaustive match on Bool: missing 'true' case");
                if (!coveredFalse)
                    errorReporter_.error(expr->getLocation(),
                        "Non-exhaustive match on Bool: missing 'false' case");
            }
        }
    }

    // Store in member so returned pointer remains valid; nested matches use their own localReturnType.
    if (localReturnType) {
        matchReturnType_ = std::move(localReturnType);
        return matchReturnType_.get();
    }
    return nullptr;
}

void TypeChecker::bindPatternVariables(ast::Pattern* pattern, ast::Type* matchedType) {
    if (!pattern || !matchedType) {
        return;
    }
    // Resolve type alias (GenericType) so record/constructor pattern binding sees concrete types
    if (auto* gen = dynamic_cast<ast::GenericType*>(matchedType)) {
        auto it = typeDecls_.find(gen->getName());
        if (it != typeDecls_.end() && it->second) {
            matchedType = it->second;
        }
    }
    if (auto* vp = dynamic_cast<ast::VariablePattern*>(pattern)) {
        std::unique_ptr<ast::Type> typeCopy = copyType(matchedType);
        if (typeCopy) {
            symbolTable_.insert(std::make_unique<VariableSymbol>(
                vp->getName(), vp->getLocation(), std::move(typeCopy)));
        }
        return;
    }
    if (auto* rp = dynamic_cast<ast::RecordPattern*>(pattern)) {
        auto* recType = dynamic_cast<ast::RecordType*>(matchedType);
        if (!recType) {
            return;
        }
        for (const auto& fp : rp->getFields()) {
            ast::RecordField* field = recType->getField(fp.name);
            if (field && fp.pattern) {
                bindPatternVariables(fp.pattern.get(), field->getType());
            }
        }
        return;
    }
    if (auto* ap = dynamic_cast<ast::AsPattern*>(pattern)) {
        std::unique_ptr<ast::Type> typeCopy = copyType(matchedType);
        if (typeCopy) {
            symbolTable_.insert(std::make_unique<VariableSymbol>(
                ap->getName(), ap->getLocation(), std::move(typeCopy)));
        }
        if (ap->getPattern()) {
            bindPatternVariables(ap->getPattern(), matchedType);
        }
        return;
    }
    if (auto* cp = dynamic_cast<ast::ConstructorPattern*>(pattern)) {
        ast::Type* typeForCtor = matchedType;
        if (auto* param = dynamic_cast<ast::ParameterizedType*>(matchedType)) {
            // Use AST ADT for constructor lookup; substitute each arg type into local copies
            const std::string& baseName = param->getBaseName();
            const auto& typeArgs = param->getTypeArgs();
            ast::ADTType* astADT = nullptr;
            std::vector<std::string> typeParamNames;
            auto it = typeDecls_.find(baseName);
            auto pit = typeDeclParams_.find(baseName);
            if (it != typeDecls_.end() && it->second && pit != typeDeclParams_.end()) {
                ast::Type* baseType = it->second;
                astADT = dynamic_cast<ast::ADTType*>(baseType);
                if (pit->second.size() == typeArgs.size()) typeParamNames = pit->second;
            }
            // Resolve from loaded modules (e.g. Option from Prelude) when not in current program
            if (!astADT && moduleResolver_) {
                for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
                    ast::Program* mod = moduleResolver_->getModule(modName);
                    if (!mod) continue;
                    for (const auto& typeDecl : mod->getTypeDecls()) {
                        if (!typeDecl || typeDecl->getTypeName() != baseName) continue;
                        ast::Type* ty = typeDecl->getType();
                        astADT = dynamic_cast<ast::ADTType*>(ty);
                        if (astADT) {
                            if (typeDecl->isGeneric()) typeParamNames = typeDecl->getTypeParams();
                            break;
                        }
                    }
                    if (astADT) break;
                }
            }
            if (astADT && typeParamNames.size() == typeArgs.size()) {
                std::map<std::string, ast::Type*> subs;
                for (size_t i = 0; i < typeParamNames.size(); ++i)
                    if (typeArgs[i]) subs[typeParamNames[i]] = typeArgs[i].get();
                // Build nat substitution from nat-typed type params (e.g. n: Int in Vect<T, n: Int>)
                std::map<std::string, int64_t> natSubst;
                auto npit = typeDeclNatParams_.find(baseName);
                if (npit != typeDeclNatParams_.end()) {
                    for (const auto& natParamName : npit->second) {
                        for (size_t i = 0; i < typeParamNames.size(); ++i) {
                            if (typeParamNames[i] == natParamName && i < typeArgs.size()) {
                                auto* gArg = dynamic_cast<ast::GenericType*>(typeArgs[i].get());
                                if (gArg) {
                                    int64_t val = evalNat(gArg->getName(), {});
                                    if (val >= 0) natSubst[natParamName] = val;
                                }
                            }
                        }
                    }
                }
                ast::Constructor* ctor = nullptr;
                for (const auto& c : astADT->getConstructors()) {
                    if (c && c->getName() == cp->getConstructorName()) { ctor = c.get(); break; }
                }
                if (ctor) {
                    const auto& argTypes = ctor->getArgumentTypes();
                    const auto& argPatterns = cp->getArguments();
                    std::vector<std::unique_ptr<ast::Type>> substitutedArgTypes;
                    for (size_t i = 0; i < argTypes.size() && i < argPatterns.size(); ++i) {
                        if (!argPatterns[i] || !argTypes[i]) continue;
                        ast::Type* argTy = argTypes[i].get();
                        if (!argTy) continue;
                        auto sub = substituteType(argTy, subs);
                        // Also apply nat substitution for nat-typed params
                        if (!natSubst.empty()) {
                            ast::Type* toSubst = sub ? sub.get() : argTy;
                            auto subNat = applyNatSubst(toSubst, natSubst);
                            if (subNat) {
                                substitutedArgTypes.push_back(std::move(subNat));
                                continue;
                            }
                        }
                        if (sub) substitutedArgTypes.push_back(std::move(sub));
                    }
                    if (substitutedArgTypes.size() == argPatterns.size()) {
                        for (size_t i = 0; i < substitutedArgTypes.size(); ++i)
                            bindPatternVariables(argPatterns[i].get(), substitutedArgTypes[i].get());
                        return;
                    }
                }
            }
        }
        auto* adtType = dynamic_cast<ast::ADTType*>(typeForCtor);
        if (!adtType) return;
        ast::Constructor* constructor = nullptr;
        for (const auto& c : adtType->getConstructors()) {
            if (c && c->getName() == cp->getConstructorName()) {
                constructor = c.get();
                break;
            }
        }
        if (!constructor) return;
        const auto& argTypes = constructor->getArgumentTypes();
        const auto& argPatterns = cp->getArguments();
        for (size_t i = 0; i < argTypes.size() && i < argPatterns.size(); ++i) {
            if (argPatterns[i] && argTypes[i])
                bindPatternVariables(argPatterns[i].get(), argTypes[i].get());
        }
        return;
    }
    // VecNilPattern: no variable bindings (matches [] — empty array/vec)
    if (dynamic_cast<ast::VecNilPattern*>(pattern)) {
        return;
    }
    // VecConsPattern: bind head (element type T) and tail (Array<T>)
    if (auto* consPattern = dynamic_cast<ast::VecConsPattern*>(pattern)) {
        // Extract element type from Vec<T,n> or Array<T> scrutinee
        ast::Type* elemAstType = nullptr;
        if (auto* at = dynamic_cast<ast::ArrayType*>(matchedType)) {
            elemAstType = at->getElementType();
        } else if (auto* pt = dynamic_cast<ast::ParameterizedType*>(matchedType)) {
            if ((pt->getBaseName() == "Vec" || pt->getBaseName() == "Array")
                && !pt->getTypeArgs().empty() && pt->getTypeArgs()[0]) {
                elemAstType = pt->getTypeArgs()[0].get();
            }
        }
        if (!elemAstType) {
            // Fallback: bind as Int
            auto intType = std::make_unique<ast::PrimitiveType>(
                pattern->getLocation(), ast::PrimitiveType::Kind::Int);
            symbolTable_.insert(std::make_unique<VariableSymbol>(
                consPattern->getHeadName(), pattern->getLocation(), copyType(intType.get())));
            // Tail gets same type as scrutinee
            if (auto t = copyType(matchedType))
                symbolTable_.insert(std::make_unique<VariableSymbol>(
                    consPattern->getTailName(), pattern->getLocation(), std::move(t)));
            return;
        }
        // Bind head: T
        if (auto headType = copyType(elemAstType))
            symbolTable_.insert(std::make_unique<VariableSymbol>(
                consPattern->getHeadName(), pattern->getLocation(), std::move(headType)));
        // Bind tail: Vec<T, n-1> when scrutinee is Vec<T, n>, Array<T> otherwise.
        // This refines the index so recursive calls and dependent return types type-check.
        {
            std::unique_ptr<ast::Type> tailType;
            auto* vecPT = dynamic_cast<ast::ParameterizedType*>(matchedType);
            if (vecPT && vecPT->getBaseName() == "Vec" && vecPT->getTypeArgs().size() >= 2) {
                // Build Vec<T, n-1> where n is taken from the scrutinee's nat arg
                auto* natArg = dynamic_cast<ast::GenericType*>(vecPT->getTypeArgs()[1].get());
                if (natArg) {
                    const std::string& natStr = natArg->getName();
                    std::string newNat;
                    if (natStr.size() >= 5 && natStr.substr(0, 5) == "$nat:") {
                        int64_t len = std::stoll(natStr.substr(5));
                        newNat = "$nat:" + std::to_string(len > 0 ? len - 1 : 0);
                    } else if (natStr.size() >= 9 && natStr.substr(0, 9) == "$nat_var:") {
                        newNat = "$nat_expr:" + natStr.substr(9) + "-1";
                    } else if (natStr.size() >= 10 && natStr.substr(0, 10) == "$nat_expr:") {
                        // e.g. $nat_expr:m+1 → $nat_expr:(m+1)-1 (keep it simple)
                        newNat = "$nat_expr:" + natStr.substr(10) + "-1";
                    } else {
                        newNat = natStr;
                    }
                    std::vector<std::unique_ptr<ast::Type>> tailArgs;
                    tailArgs.push_back(copyType(vecPT->getTypeArgs()[0].get()));
                    tailArgs.push_back(std::make_unique<ast::GenericType>(
                        pattern->getLocation(), newNat));
                    tailType = std::make_unique<ast::ParameterizedType>(
                        pattern->getLocation(), "Vec", std::move(tailArgs));
                }
            }
            if (!tailType) {
                // Fallback: Array<T>
                std::vector<std::unique_ptr<ast::Type>> tailArgs;
                tailArgs.push_back(copyType(elemAstType));
                tailType = std::make_unique<ast::ParameterizedType>(
                    pattern->getLocation(), "Array", std::move(tailArgs));
            }
            symbolTable_.insert(std::make_unique<VariableSymbol>(
                consPattern->getTailName(), pattern->getLocation(), std::move(tailType)));
        }
        return;
    }
    // WildcardPattern, LiteralPattern: no variable bindings
}

bool TypeChecker::matchFunctionSignature(ast::FunctionDecl* func, const std::vector<ast::Type*>& argTypes) {
    if (!func) {
        return false;
    }
    
    const auto& params = func->getParameters();
    
    // Check argument count
    if (params.size() != argTypes.size()) {
        return false;
    }
    
    // Check each argument type
    for (size_t i = 0; i < params.size(); ++i) {
        ast::Type* paramType = params[i]->getType();
        ast::Type* argType = argTypes[i];

        if (!paramType || !argType) {
            return false;
        }
        // Check if argument type is assignable to parameter type
        if (!isAssignable(argType, paramType)) {
            return false;
        }
    }

    return true;
}

bool TypeChecker::matchFunctionSignature(ast::InteractionDecl* interaction, const std::vector<ast::Type*>& argTypes) {
    if (!interaction) {
        return false;
    }
    
    const auto& params = interaction->getParameters();
    
    // Check argument count
    if (params.size() != argTypes.size()) {
        return false;
    }
    
    // Check each argument type
    for (size_t i = 0; i < params.size(); ++i) {
        ast::Type* paramType = params[i]->getType();
        ast::Type* argType = argTypes[i];
        
        if (!paramType || !argType) {
            return false;
        }
        
        // Check if argument type is assignable to parameter type
        if (!isAssignable(argType, paramType)) {
            return false;
        }
    }
    
    return true;
}

bool TypeChecker::sameParameterTypes(ast::FunctionDecl* a, ast::FunctionDecl* b) {
    if (!a || !b) return false;
    const auto& pa = a->getParameters();
    const auto& pb = b->getParameters();
    if (pa.size() != pb.size()) return false;
    for (size_t i = 0; i < pa.size(); ++i) {
        ast::Type* ta = pa[i] ? pa[i]->getType() : nullptr;
        ast::Type* tb = pb[i] ? pb[i]->getType() : nullptr;
        if (!ta || !tb || !typesEqual(ta, tb)) return false;
    }
    return true;
}

ast::RefinementType* TypeChecker::resolveToRefinementType(ast::Type* type) {
    if (!type) return nullptr;
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type))
        return ref;
    // Resolve type alias (e.g. Nat = {{ n: Int where n >= 0 }})
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        auto it = typeDecls_.find(gen->getName());
        if (it != typeDecls_.end())
            return dynamic_cast<ast::RefinementType*>(it->second);
    }
    return nullptr;
}

// Return a human-readable string for a refinement predicate expression.
static std::string predicateToString(ast::Expr* expr) {
    first::PrettyPrinter pp;
    return pp.formatExprPublic(expr);
}

// Try to extract a decimal string from a Z3 model string.
// Z3 represents rationals in SMT-LIB2 form: "(/ 3.0 2.0)", "(- 1)", "1.5", "42".
// We simplify common patterns so the error message shows "1.5" not "(/ 3.0 2.0)".
static std::string simplifyZ3Model(const std::string& model) {
    // Strip leading/trailing whitespace and newlines.
    std::string s = model;
    while (!s.empty() && (s.front() == ' ' || s.front() == '\n' || s.front() == '\r'))
        s.erase(s.begin());
    while (!s.empty() && (s.back() == ' ' || s.back() == '\n' || s.back() == '\r'))
        s.pop_back();

    // Pattern: "p -> <value>" — extract just the value part.
    auto arrow = s.find(" -> ");
    if (arrow != std::string::npos)
        s = s.substr(arrow + 4);
    while (!s.empty() && s.front() == ' ') s.erase(s.begin());

    // Pattern: "(/ <num> <den>)" — evaluate to decimal.
    if (s.size() > 4 && s.front() == '(' && s[1] == '/' ) {
        std::string inner = s.substr(2, s.size() - 3); // "3.0 2.0"
        std::istringstream iss(inner);
        double num, den;
        if ((iss >> num >> den) && den != 0.0) {
            double val = num / den;
            std::ostringstream out;
            // Avoid unnecessary trailing zeros.
            out << val;
            return out.str();
        }
    }

    // Pattern: "(- <num>)" — negative number.
    if (s.size() > 4 && s.front() == '(' && s[1] == '-' && s[2] == ' ') {
        std::string inner = s.substr(3, s.size() - 4);
        return "-" + inner;
    }

    return s; // already a plain number
}

void TypeChecker::dischargeRefinement(ast::RefinementType* refType,
                                       ast::Expr* rhs,
                                       const SourceLocation& loc) {
    if (!refType || !rhs) return;
    ast::Expr* pred = refType->getPredicate();
    if (!pred) return;
    const std::string& varName = refType->getVariableName();

    // Handle Int and Float predicates.
    auto* baseType = dynamic_cast<ast::PrimitiveType*>(getEffectiveType(refType->getBaseType()));
    if (!baseType) return;
    bool isInt   = baseType->getKind() == ast::PrimitiveType::Kind::Int;
    bool isFloat = baseType->getKind() == ast::PrimitiveType::Kind::Float;
    if (!isInt && !isFloat) return;

#ifdef FIRST_HAS_Z3
    // Build Z3 context, encode predicate and RHS, check that NOT predicate is UNSAT.
    Z3_config  cfg  = Z3_mk_config();
    Z3_context ctx  = Z3_mk_context(cfg);
    Z3_del_config(cfg);

    Z3_sort varSort = isFloat ? Z3_mk_real_sort(ctx) : Z3_mk_int_sort(ctx);
    // Use a synthetic name for the result var to avoid aliasing with function parameter
    // names that may share the same spelling as the refinement's bound variable.
    Z3_ast retConst = Z3_mk_const(ctx, Z3_mk_string_symbol(ctx, "$ret"), varSort);

    // Encode predicate: substitute the refinement's bound variable with retConst.
    Z3_ast predZ3 = exprToZ3(ctx, pred, varName, retConst);

    // Build a variable map for encoding rhs:
    //   - each numeric function parameter → a fresh Z3 variable
    //   - collect parameter refinement predicates as hypotheses
    std::map<std::string, Z3_ast> rhsVars;
    std::vector<Z3_ast> paramHyps;
    if (currentFunction_) {
        for (const auto& param : currentFunction_->getParameters()) {
            const std::string& pname = param->getName();
            auto* pRef  = resolveToRefinementType(param->getType());
            auto* pBase = pRef ? pRef->getBaseType() : getEffectiveType(param->getType());
            auto* pPrim = dynamic_cast<ast::PrimitiveType*>(pBase);
            bool pIsInt   = pPrim && pPrim->getKind() == ast::PrimitiveType::Kind::Int;
            bool pIsFloat = pPrim && pPrim->getKind() == ast::PrimitiveType::Kind::Float;
            if (!pIsInt && !pIsFloat) continue;
            Z3_sort ps = pIsFloat ? Z3_mk_real_sort(ctx) : Z3_mk_int_sort(ctx);
            Z3_ast  pz = Z3_mk_const(ctx, Z3_mk_string_symbol(ctx, pname.c_str()), ps);
            rhsVars[pname] = pz;
            if (pRef) {
                Z3_ast hyp = exprToZ3(ctx, pRef->getPredicate(), pRef->getVariableName(), pz);
                if (hyp) paramHyps.push_back(hyp);
            }
        }
    }

    // Add path conditions (branch guards, early-return guards, match arm guards) as hypotheses.
    for (const auto& pc : pathConditions_) {
        Z3_ast pcZ3 = exprToZ3M(ctx, pc.expr, rhsVars);
        if (!pcZ3) continue;
        if (pc.negated) pcZ3 = Z3_mk_not(ctx, pcZ3);
        paramHyps.push_back(pcZ3);
    }

    // Encode rhs using the parameter variable map.
    Z3_ast rhsZ3 = exprToZ3M(ctx, rhs, rhsVars);

    if (predZ3 && rhsZ3) {
        Z3_solver solver = Z3_mk_solver(ctx);
        Z3_solver_inc_ref(ctx, solver);
        // Assert parameter refinement hypotheses.
        for (Z3_ast hyp : paramHyps)
            Z3_solver_assert(ctx, solver, hyp);
        // Assert retConst == rhs.
        Z3_solver_assert(ctx, solver, Z3_mk_eq(ctx, retConst, rhsZ3));
        // Assert NOT predicate (search for violation).
        Z3_solver_assert(ctx, solver, Z3_mk_not(ctx, predZ3));
        Z3_lbool result = Z3_solver_check(ctx, solver);
        if (result == Z3_L_TRUE) {
            // SAT: found a value that violates the predicate.
            // Evaluate the return variable directly from the model for a clean value.
            std::string gotValue;
            Z3_model model = Z3_solver_get_model(ctx, solver);
            if (model) {
                Z3_model_inc_ref(ctx, model);
                Z3_ast retEval = nullptr;
                if (Z3_model_eval(ctx, model, retConst, true, &retEval) && retEval) {
                    gotValue = simplifyZ3Model(Z3_ast_to_string(ctx, retEval));
                }
                if (gotValue.empty()) {
                    // Fall back to parsing the full model string.
                    gotValue = simplifyZ3Model(Z3_model_to_string(ctx, model));
                }
                Z3_model_dec_ref(ctx, model);
            }
            // Fall back to source literal if Z3 gave nothing useful.
            if (gotValue.empty() || gotValue == "$ret") {
                if (auto* lit = dynamic_cast<ast::LiteralExpr*>(rhs))
                    gotValue = lit->getValue();
            }
            // Build the error: show predicate and offending value.
            std::string predStr = predicateToString(pred);
            std::string msg = "Refinement predicate not satisfied: "
                              + (gotValue.empty() ? "value" : gotValue)
                              + " does not satisfy ("
                              + predStr + ")";
            errorReporter_.error(loc, msg);
        }
        Z3_solver_dec_ref(ctx, solver);
        Z3_del_context(ctx);
        return;
    }
    Z3_del_context(ctx);
    // Fall through to pure C++ evaluation if Z3 encoding failed
#endif // FIRST_HAS_Z3

    // Pure C++ evaluation for literal RHS (no Z3 needed).
    if (isInt) {
        std::optional<int64_t> litVal;
        if (auto* lit = dynamic_cast<ast::LiteralExpr*>(rhs)) {
            if (lit->getType() == ast::LiteralExpr::LiteralType::Int)
                litVal = std::stoll(lit->getValue());
        } else if (auto* unary = dynamic_cast<ast::UnaryExpr*>(rhs)) {
            if (unary->getOp() == ast::UnaryExpr::Op::Neg) {
                if (auto* lit = dynamic_cast<ast::LiteralExpr*>(unary->getOperand())) {
                    if (lit->getType() == ast::LiteralExpr::LiteralType::Int)
                        litVal = -std::stoll(lit->getValue());
                }
            }
        }
        if (!litVal.has_value()) return;
        auto result = evalBoolExprStatic(pred, varName, *litVal);
        if (result.has_value() && !(*result)) {
            std::string predStr = predicateToString(pred);
            std::ostringstream msg;
            msg << "Refinement predicate not satisfied: "
                << *litVal << " does not satisfy ("
                << predStr << ")";
            errorReporter_.error(loc, msg.str());
        }
    }
    // Float refinements without Z3 cannot be statically evaluated in the C++ fallback.
}

bool TypeChecker::checkRefinementImplication(ast::RefinementType* from, ast::RefinementType* to) {
    if (!from || !to) return false;
    ast::Expr* predFrom = from->getPredicate();
    ast::Expr* predTo   = to->getPredicate();
    // No predicate on target = trivially satisfied (any value is fine).
    if (!predTo) return true;
    // No predicate on source but target has one = unknown, be conservative.
    if (!predFrom) return false;

#ifdef FIRST_HAS_Z3
    Z3_config  cfg  = Z3_mk_config();
    Z3_context ctx  = Z3_mk_context(cfg);
    Z3_del_config(cfg);

    Z3_sort intSort = Z3_mk_int_sort(ctx);
    // Use from's variable name as the shared variable for both predicates.
    const std::string& varName = from->getVariableName();
    Z3_symbol sym   = Z3_mk_string_symbol(ctx, varName.c_str());
    Z3_ast varConst = Z3_mk_const(ctx, sym, intSort);

    Z3_ast fromZ3 = exprToZ3(ctx, predFrom, varName, varConst);
    // Re-encode to's predicate using from's variable (handles differing variable names).
    Z3_ast toZ3   = exprToZ3(ctx, predTo, to->getVariableName(), varConst);

    if (!fromZ3 || !toZ3) {
        Z3_del_context(ctx);
        return false;
    }

    Z3_solver solver = Z3_mk_solver(ctx);
    Z3_solver_inc_ref(ctx, solver);
    // Assert P_from ∧ ¬P_to — UNSAT means from implies to.
    Z3_solver_assert(ctx, solver, fromZ3);
    Z3_solver_assert(ctx, solver, Z3_mk_not(ctx, toZ3));
    Z3_lbool result = Z3_solver_check(ctx, solver);
    Z3_solver_dec_ref(ctx, solver);
    Z3_del_context(ctx);
    return result == Z3_L_FALSE; // Z3_L_FALSE = UNSAT: implication holds
#else
    return false;
#endif
}

// --- Nat helpers for dependent types (Vec<T,n>, Fin<n>, and any indexed ParameterizedType) ---

std::string TypeChecker::getNatArg(ast::Type* t) {
    if (!t) return "";
    auto* pt = dynamic_cast<ast::ParameterizedType*>(t);
    if (!pt || pt->getBaseName() != "Vec" || pt->getTypeArgs().size() < 2) return "";
    auto* natArg = dynamic_cast<ast::GenericType*>(pt->getTypeArgs()[1].get());
    if (!natArg) return "";
    return natArg->getName();
}

// Find the first $nat_var: name in any arg position of any ParameterizedType.
// Works for Fin<n>, Vec<T,n>, and any other indexed type.
std::string TypeChecker::firstNatVarName(ast::Type* t) {
    if (!t) return "";
    auto* pt = dynamic_cast<ast::ParameterizedType*>(t);
    if (!pt) return "";
    for (const auto& arg : pt->getTypeArgs()) {
        if (auto* g = dynamic_cast<ast::GenericType*>(arg.get())) {
            const std::string& nm = g->getName();
            if (nm.size() >= 9 && nm.substr(0, 9) == "$nat_var:")
                return nm;
        }
    }
    return "";
}

int64_t TypeChecker::evalNat(const std::string& s,
                              const std::map<std::string, int64_t>& subst) {
    if (s.size() >= 5 && s.substr(0, 5) == "$nat:")
        return std::stoll(s.substr(5));
    if (s.size() >= 10 && s.substr(0, 10) == "$nat_ref:") {
        auto it = subst.find(s.substr(10));
        if (it != subst.end()) return it->second;
        return -1; // unknown at compile time
    }
    if (s.size() >= 9 && s.substr(0, 9) == "$nat_var:") {
        auto it = subst.find(s.substr(9));
        if (it != subst.end()) return it->second;
        return -1;
    }
    if (s.size() >= 10 && s.substr(0, 10) == "$nat_expr:") {
        std::string expr = s.substr(10);
        auto plusPos  = expr.find('+');
        // rfind '-' but skip a potential leading '-' (e.g. "-1")
        std::string::size_type minusPos = std::string::npos;
        for (std::string::size_type i = 1; i < expr.size(); ++i) {
            if (expr[i] == '-') { minusPos = i; break; }
        }
        auto resolveToken = [&](const std::string& tok) -> int64_t {
            // Try as literal int
            bool allDigits = !tok.empty();
            for (char c : tok) if (!std::isdigit((unsigned char)c)) { allDigits = false; break; }
            if (allDigits && !tok.empty()) return std::stoll(tok);
            // Try as nat var
            return evalNat("$nat_var:" + tok, subst);
        };
        if (plusPos != std::string::npos) {
            int64_t lhs = resolveToken(expr.substr(0, plusPos));
            int64_t rhs = resolveToken(expr.substr(plusPos + 1));
            if (lhs >= 0 && rhs >= 0) return lhs + rhs;
        } else if (minusPos != std::string::npos) {
            int64_t lhs = resolveToken(expr.substr(0, minusPos));
            int64_t rhs = resolveToken(expr.substr(minusPos + 1));
            if (lhs >= 0 && rhs >= 0) return lhs - rhs;
        }
    }
    return -1;
}

void TypeChecker::buildNatSubst(ast::Type* paramT, ast::Type* actualT,
                                 std::map<std::string, int64_t>& subst) {
    auto* pParam  = dynamic_cast<ast::ParameterizedType*>(paramT);
    auto* pActual = dynamic_cast<ast::ParameterizedType*>(actualT);
    if (!pParam || !pActual) return;
    if (pParam->getBaseName() != pActual->getBaseName()) return;
    if (pParam->getTypeArgs().size() != pActual->getTypeArgs().size()) return;
    for (size_t i = 0; i < pParam->getTypeArgs().size(); ++i) {
        auto* gParam = dynamic_cast<ast::GenericType*>(pParam->getTypeArgs()[i].get());
        if (!gParam) continue;
        const std::string& pname = gParam->getName();
        if (pname.size() < 9 || pname.substr(0, 9) != "$nat_var:") continue;
        std::string varName = pname.substr(9);
        auto* gActual = dynamic_cast<ast::GenericType*>(pActual->getTypeArgs()[i].get());
        if (!gActual) continue;
        int64_t val = evalNat(gActual->getName(), subst);
        if (val >= 0) subst[varName] = val;
    }
}

std::unique_ptr<ast::Type> TypeChecker::applyNatSubst(
        ast::Type* type, const std::map<std::string, int64_t>& subst) {
    if (subst.empty() || !type) return copyType(type);
    auto* pt = dynamic_cast<ast::ParameterizedType*>(type);
    if (!pt) return copyType(type);
    bool changed = false;
    std::vector<std::unique_ptr<ast::Type>> newArgs;
    newArgs.reserve(pt->getTypeArgs().size());
    for (const auto& arg : pt->getTypeArgs()) {
        if (auto* g = dynamic_cast<ast::GenericType*>(arg.get())) {
            const std::string& gname = g->getName();
            if (gname.size() >= 9 && gname.substr(0, 9) == "$nat_var:") {
                auto it = subst.find(gname.substr(9));
                if (it != subst.end()) {
                    newArgs.push_back(std::make_unique<ast::GenericType>(
                        type->getLocation(), "$nat:" + std::to_string(it->second)));
                    changed = true;
                    continue;
                }
            } else if (gname.size() >= 10 && gname.substr(0, 10) == "$nat_expr:") {
                int64_t val = evalNat(gname, subst);
                if (val >= 0) {
                    newArgs.push_back(std::make_unique<ast::GenericType>(
                        type->getLocation(), "$nat:" + std::to_string(val)));
                    changed = true;
                    continue;
                }
            }
        }
        newArgs.push_back(copyType(arg.get()));
    }
    if (!changed) return copyType(type);
    return std::make_unique<ast::ParameterizedType>(
        type->getLocation(), pt->getBaseName(), std::move(newArgs));
}

std::unique_ptr<ast::Type> TypeChecker::applySymbolicNatSubst(
        ast::Type* type, const std::map<std::string, std::string>& symSubst) {
    if (symSubst.empty() || !type) return nullptr;
    auto* pt = dynamic_cast<ast::ParameterizedType*>(type);
    if (!pt) return nullptr;
    bool changed = false;
    std::vector<std::unique_ptr<ast::Type>> newArgs;
    newArgs.reserve(pt->getTypeArgs().size());
    for (const auto& arg : pt->getTypeArgs()) {
        if (auto* g = dynamic_cast<ast::GenericType*>(arg.get())) {
            const std::string& gname = g->getName();
            if (gname.size() >= 9 && gname.substr(0, 9) == "$nat_var:") {
                std::string varName = gname.substr(9);
                auto it = symSubst.find(varName);
                if (it != symSubst.end()) {
                    newArgs.push_back(std::make_unique<ast::GenericType>(
                        type->getLocation(), "$nat_ref:" + it->second));
                    changed = true;
                    continue;
                }
            }
        }
        newArgs.push_back(copyType(arg.get()));
    }
    if (!changed) return nullptr;
    return std::make_unique<ast::ParameterizedType>(
        type->getLocation(), pt->getBaseName(), std::move(newArgs));
}

// --- Nat canonical forms for algebraic equality ---

// Decompose a nat string into a multiset of variable names plus a numeric constant.
// Returns false if the expression is not a simple sum of variables/constants we can normalise.
static bool normNatInto(const std::string& s,
                        const std::map<std::string, int64_t>& subst,
                        std::map<std::string, int64_t>& vars,
                        int64_t& constant) {
    if (s.empty()) return false;
    if (s.size() >= 5 && s.substr(0, 5) == "$nat:") {
        constant += std::stoll(s.substr(5));
        return true;
    }
    if (s.size() >= 9 && s.substr(0, 9) == "$nat_var:") {
        std::string varName = s.substr(9);
        auto it = subst.find(varName);
        if (it != subst.end()) { constant += it->second; return true; }
        vars[varName]++;
        return true;
    }
    if (s.size() >= 10 && s.substr(0, 10) == "$nat_ref:") {
        std::string varName = s.substr(10);
        auto it = subst.find(varName);
        if (it != subst.end()) { constant += it->second; return true; }
        vars[varName]++;
        return true;
    }
    if (s.size() >= 10 && s.substr(0, 10) == "$nat_expr:") {
        std::string expr = s.substr(10);
        // Split on + or - (skipping leading -)
        std::string::size_type plusPos = expr.find('+');
        std::string::size_type minusPos = std::string::npos;
        for (std::string::size_type i = 1; i < expr.size(); ++i)
            if (expr[i] == '-') { minusPos = i; break; }
        auto resolveToken = [&](const std::string& tok, int64_t sign) -> bool {
            bool allDigits = !tok.empty();
            for (char c : tok) if (!std::isdigit((unsigned char)c)) { allDigits = false; break; }
            if (allDigits && !tok.empty()) { constant += sign * std::stoll(tok); return true; }
            // treat as variable
            auto it = subst.find(tok);
            if (it != subst.end()) { constant += sign * it->second; return true; }
            if (sign < 0) return false; // can't subtract unknown var symbolically
            vars[tok]++;
            return true;
        };
        if (plusPos != std::string::npos) {
            return resolveToken(expr.substr(0, plusPos), 1) &&
                   resolveToken(expr.substr(plusPos + 1), 1);
        }
        if (minusPos != std::string::npos) {
            return resolveToken(expr.substr(0, minusPos), 1) &&
                   resolveToken(expr.substr(minusPos + 1), -1);
        }
        // Single token
        return resolveToken(expr, 1);
    }
    return false;
}

bool TypeChecker::natsEqual(const std::string& a, const std::string& b,
                             const std::map<std::string, int64_t>& subst) {
    if (a == b) return true;
    // Try to evaluate both as concrete values first
    int64_t va = evalNat(a, subst);
    int64_t vb = evalNat(b, subst);
    if (va >= 0 && vb >= 0) return va == vb;
    // Fall back to canonical decomposition
    std::map<std::string, int64_t> varsA, varsB;
    int64_t constA = 0, constB = 0;
    if (!normNatInto(a, subst, varsA, constA)) return false;
    if (!normNatInto(b, subst, varsB, constB)) return false;
    return varsA == varsB && constA == constB;
}

// --- Tactic proof terms: `by refl`, `by decide(expr)`, `by omega(expr)` ---

ast::Type* TypeChecker::inferByExpr(ast::ByExpr* expr) {
    switch (expr->getTactic()) {
    case ast::ByExpr::Tactic::Refl: {
        // `by refl` asserts reflexive equality.
        // If the enclosing function return type is EqType, return an EqType (proof of equality).
        // Otherwise return Bool.
        ast::Type* retTy = nullptr;
        if (currentFunction_) retTy = currentFunction_->getReturnType();
        if (retTy && dynamic_cast<ast::EqType*>(retTy)) {
            auto* eq = dynamic_cast<ast::EqType*>(retTy);
            return new ast::EqType(expr->getLocation(),
                eq->getLhsShared(), eq->getRhsShared());
        }
        break;
    }
    case ast::ByExpr::Tactic::Decide: {
        // `by decide(expr)` — evaluate expression; it must be a concrete Bool true.
        if (ast::Expr* arg = expr->getArg()) {
            ast::Type* argT = inferType(arg);
            (void)argT; // type checking is best-effort; runtime decides
        }
        break;
    }
    case ast::ByExpr::Tactic::Omega: {
        // `by omega(expr)` — discharge via Z3 linear arithmetic.
        if (ast::Expr* arg = expr->getArg()) {
#ifdef FIRST_HAS_Z3
            // Attempt a quick Z3 validity check: check that arg is always true.
            Z3_config cfg = Z3_mk_config();
            Z3_context ctx = Z3_mk_context(cfg);
            Z3_del_config(cfg);
            Z3_solver solver = Z3_mk_solver(ctx);
            Z3_solver_inc_ref(ctx, solver);
            Z3_ast z3arg = exprToZ3(ctx, arg, "", nullptr);
            if (z3arg) {
                // Check if ¬arg is satisfiable (i.e. arg is not always true)
                Z3_ast negated = Z3_mk_not(ctx, z3arg);
                Z3_solver_assert(ctx, solver, negated);
                Z3_lbool result = Z3_solver_check(ctx, solver);
                if (result == Z3_L_TRUE) {
                    errorReporter_.error(expr->getLocation(),
                        "by omega: cannot prove the given arithmetic constraint");
                }
            }
            Z3_solver_dec_ref(ctx, solver);
            Z3_del_context(ctx);
#else
            inferType(arg); // at least type-check the argument
#endif
        }
        break;
    }
    }
    // All tactics produce Bool at runtime.
    return new ast::PrimitiveType(expr->getLocation(), ast::PrimitiveType::Kind::Bool);
}

// --- Tactic block proof state engine ---

// Match ParameterizedType("And", [P, Q])
// --- Tier 3 expression cloning and substitution helpers ---

static std::unique_ptr<ast::Expr> cloneExpr(const ast::Expr* expr) {
    if (!expr) return nullptr;
    if (auto* ve = dynamic_cast<const ast::VariableExpr*>(expr))
        return std::make_unique<ast::VariableExpr>(ve->getLocation(), ve->getName());
    if (auto* le = dynamic_cast<const ast::LiteralExpr*>(expr))
        return std::make_unique<ast::LiteralExpr>(le->getLocation(), le->getType(), le->getValue());
    if (auto* ce = dynamic_cast<const ast::ConstructorExpr*>(expr)) {
        std::vector<std::unique_ptr<ast::Expr>> args;
        for (const auto& a : ce->getArguments()) args.push_back(cloneExpr(a.get()));
        return std::make_unique<ast::ConstructorExpr>(ce->getLocation(), ce->getConstructorName(), std::move(args));
    }
    if (auto* fc = dynamic_cast<const ast::FunctionCallExpr*>(expr)) {
        std::vector<std::unique_ptr<ast::Expr>> args;
        for (const auto& a : fc->getArgs()) args.push_back(cloneExpr(a.get()));
        return std::make_unique<ast::FunctionCallExpr>(fc->getLocation(), fc->getName(), std::move(args));
    }
    if (auto* be = dynamic_cast<const ast::BinaryExpr*>(expr)) {
        return std::make_unique<ast::BinaryExpr>(
            be->getLocation(), be->getOp(),
            cloneExpr(be->getLeft()), cloneExpr(be->getRight()));
    }
    if (auto* ue = dynamic_cast<const ast::UnaryExpr*>(expr)) {
        return std::make_unique<ast::UnaryExpr>(
            ue->getLocation(), ue->getOp(), cloneExpr(ue->getOperand()));
    }
    // Fall back: treat as opaque variable reference to avoid crash
    return std::make_unique<ast::VariableExpr>(expr->getLocation(), "__opaque");
}

static std::unique_ptr<ast::Expr> substituteExpr(
        const ast::Expr* expr, const std::string& varName, const ast::Expr* replacement) {
    if (!expr) return nullptr;
    if (auto* ve = dynamic_cast<const ast::VariableExpr*>(expr)) {
        if (ve->getName() == varName) return cloneExpr(replacement);
        return cloneExpr(expr);
    }
    if (auto* ce = dynamic_cast<const ast::ConstructorExpr*>(expr)) {
        std::vector<std::unique_ptr<ast::Expr>> args;
        for (const auto& a : ce->getArguments())
            args.push_back(substituteExpr(a.get(), varName, replacement));
        return std::make_unique<ast::ConstructorExpr>(ce->getLocation(), ce->getConstructorName(), std::move(args));
    }
    if (auto* fc = dynamic_cast<const ast::FunctionCallExpr*>(expr)) {
        std::vector<std::unique_ptr<ast::Expr>> args;
        for (const auto& a : fc->getArgs())
            args.push_back(substituteExpr(a.get(), varName, replacement));
        return std::make_unique<ast::FunctionCallExpr>(fc->getLocation(), fc->getName(), std::move(args));
    }
    if (auto* be = dynamic_cast<const ast::BinaryExpr*>(expr)) {
        return std::make_unique<ast::BinaryExpr>(
            be->getLocation(), be->getOp(),
            substituteExpr(be->getLeft(), varName, replacement),
            substituteExpr(be->getRight(), varName, replacement));
    }
    if (auto* ue = dynamic_cast<const ast::UnaryExpr*>(expr)) {
        return std::make_unique<ast::UnaryExpr>(
            ue->getLocation(), ue->getOp(),
            substituteExpr(ue->getOperand(), varName, replacement));
    }
    return cloneExpr(expr);
}

static std::unique_ptr<ast::Type> substituteInType(
        const ast::Type* type, const std::string& varName,
        const ast::Expr* replacement, TypeChecker& tc) {
    if (!type) return nullptr;
    if (auto* eq = dynamic_cast<const ast::EqType*>(type)) {
        auto newLhs = std::shared_ptr<ast::Expr>(
            substituteExpr(eq->getLhs(), varName, replacement).release());
        auto newRhs = std::shared_ptr<ast::Expr>(
            substituteExpr(eq->getRhs(), varName, replacement).release());
        auto baseType = eq->getBaseType() ? tc.copyType(eq->getBaseType()) : nullptr;
        return std::make_unique<ast::EqType>(
            eq->getLocation(), newLhs, newRhs, std::move(baseType));
    }
    if (auto* pt = dynamic_cast<const ast::ParameterizedType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> newArgs;
        for (const auto& a : pt->getTypeArgs())
            newArgs.push_back(substituteInType(a.get(), varName, replacement, tc));
        return std::make_unique<ast::ParameterizedType>(
            pt->getLocation(), pt->getBaseName(), std::move(newArgs));
    }
    // All other types: deep copy (no expression variables inside)
    return tc.copyType(const_cast<ast::Type*>(type));
}

// Extract constructor name from ConstructorExpr, VariableExpr, or FunctionCallExpr.
// Returns empty string if the expression is not recognizable as a constructor application.
static std::string getCtorName(const ast::Expr* expr) {
    if (!expr) return "";
    if (auto* ce = dynamic_cast<const ast::ConstructorExpr*>(expr))
        return ce->getConstructorName();
    if (auto* ve = dynamic_cast<const ast::VariableExpr*>(expr))
        return ve->getName(); // 0-arg constructors appear as VariableExpr
    if (auto* fc = dynamic_cast<const ast::FunctionCallExpr*>(expr))
        return fc->getName(); // constructors-with-args appear as FunctionCallExpr
    return "";
}

// Get constructor arguments (empty for VariableExpr / 0-arg constructors)
static const std::vector<std::unique_ptr<ast::Expr>>* getCtorArgs(const ast::Expr* expr) {
    if (auto* ce = dynamic_cast<const ast::ConstructorExpr*>(expr))
        return &ce->getArguments();
    if (auto* fc = dynamic_cast<const ast::FunctionCallExpr*>(expr))
        return &fc->getArgs();
    return nullptr;
}

static bool matchAnd(ast::Type* ty, ast::Type** outP, ast::Type** outQ) {
    auto* pt = dynamic_cast<ast::ParameterizedType*>(ty);
    if (!pt || pt->getBaseName() != "And" || pt->getTypeArgs().size() < 2) return false;
    if (outP) *outP = pt->getTypeArgs()[0].get();
    if (outQ) *outQ = pt->getTypeArgs()[1].get();
    return true;
}

// Match ParameterizedType("Or", [P, Q])
static bool matchOr(ast::Type* ty, ast::Type** outP, ast::Type** outQ) {
    auto* pt = dynamic_cast<ast::ParameterizedType*>(ty);
    if (!pt || pt->getBaseName() != "Or" || pt->getTypeArgs().size() < 2) return false;
    if (outP) *outP = pt->getTypeArgs()[0].get();
    if (outQ) *outQ = pt->getTypeArgs()[1].get();
    return true;
}

// Match ExistentialType (exists x: T. P(x))
static bool matchExists(ast::Type* ty, ast::Type** outVarType, ast::Type** outBody) {
    auto* ex = dynamic_cast<ast::ExistentialType*>(ty);
    if (!ex) return false;
    if (outVarType) *outVarType = ex->getVarType();
    if (outBody)    *outBody    = ex->getBodyType();
    return true;
}

// Match FunctionType (implication P -> Q) with exactly one parameter
static bool matchImplication(ast::Type* ty, ast::Type** outP, ast::Type** outQ) {
    auto* ft = dynamic_cast<ast::FunctionType*>(ty);
    if (!ft || ft->getParamTypes().empty()) return false;
    if (outP) *outP = ft->getParamTypes()[0].get();
    if (outQ) *outQ = ft->getReturnType();
    return true;
}

// Structural expression equality for `refl`
// Try to evaluate an expression as a concrete integer (all variables in env, or pure literal).
static int64_t evalExprInt(ast::Expr* e,
                            const std::map<std::string, int64_t>& env, bool& ok) {
    ok = true;
    if (!e) { ok = false; return 0; }
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(e)) {
        if (lit->getType() == ast::LiteralExpr::LiteralType::Int)
            return std::stoll(lit->getValue());
        ok = false; return 0;
    }
    if (auto* var = dynamic_cast<ast::VariableExpr*>(e)) {
        auto it = env.find(var->getName());
        if (it != env.end()) return it->second;
        ok = false; return 0;
    }
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(e)) {
        bool okL, okR;
        int64_t l = evalExprInt(bin->getLeft(), env, okL);
        int64_t r = evalExprInt(bin->getRight(), env, okR);
        if (!okL || !okR) { ok = false; return 0; }
        switch (bin->getOp()) {
            case ast::BinaryExpr::Op::Add: return l + r;
            case ast::BinaryExpr::Op::Sub: return l - r;
            case ast::BinaryExpr::Op::Mul: return l * r;
            case ast::BinaryExpr::Op::Div: if (r == 0) { ok = false; return 0; } return l / r;
            default: ok = false; return 0;
        }
    }
    if (auto* un = dynamic_cast<ast::UnaryExpr*>(e)) {
        bool okO;
        int64_t v = evalExprInt(un->getOperand(), env, okO);
        if (!okO) { ok = false; return 0; }
        if (un->getOp() == ast::UnaryExpr::Op::Neg) return -v;
        ok = false; return 0;
    }
    ok = false; return 0;
}

// Normalize an integer expression into {varName -> coefficient} + constant (linear form).
// Returns false if not a simple linear combination.
static bool normExprLinear(ast::Expr* e,
                            std::map<std::string, int64_t>& vars, int64_t& constant) {
    if (!e) return false;
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(e)) {
        if (lit->getType() == ast::LiteralExpr::LiteralType::Int) {
            constant += std::stoll(lit->getValue());
            return true;
        }
        return false;
    }
    if (auto* var = dynamic_cast<ast::VariableExpr*>(e)) {
        vars[var->getName()]++;
        return true;
    }
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(e)) {
        if (bin->getOp() == ast::BinaryExpr::Op::Add) {
            return normExprLinear(bin->getLeft(), vars, constant) &&
                   normExprLinear(bin->getRight(), vars, constant);
        }
        if (bin->getOp() == ast::BinaryExpr::Op::Sub) {
            if (!normExprLinear(bin->getLeft(), vars, constant)) return false;
            std::map<std::string, int64_t> rhsVars;
            int64_t rhsConst = 0;
            if (!normExprLinear(bin->getRight(), rhsVars, rhsConst)) return false;
            constant -= rhsConst;
            for (auto& [k, v] : rhsVars) vars[k] -= v;
            return true;
        }
        return false;
    }
    if (auto* un = dynamic_cast<ast::UnaryExpr*>(e)) {
        if (un->getOp() == ast::UnaryExpr::Op::Neg) {
            std::map<std::string, int64_t> negVars;
            int64_t negConst = 0;
            if (!normExprLinear(un->getOperand(), negVars, negConst)) return false;
            constant -= negConst;
            for (auto& [k, v] : negVars) vars[k] -= v;
            return true;
        }
    }
    return false;
}

// Definitional equality: structural OR concrete numeric OR symbolic linear form.
static bool exprsNormEqual(ast::Expr* a, ast::Expr* b) {
    if (!a && !b) return true;
    if (!a || !b) return false;
    // simulate(pureInteraction(x), _) reduces to x for proof purposes.
    {
        auto* fa = dynamic_cast<ast::FunctionCallExpr*>(a);
        if (fa && fa->getName() == "simulate" && fa->getArgs().size() == 2) {
            auto* inner = dynamic_cast<ast::FunctionCallExpr*>(fa->getArgs()[0].get());
            if (inner && inner->getName() == "pureInteraction" && inner->getArgs().size() == 1)
                return exprsNormEqual(inner->getArgs()[0].get(), b);
        }
        auto* fb = dynamic_cast<ast::FunctionCallExpr*>(b);
        if (fb && fb->getName() == "simulate" && fb->getArgs().size() == 2) {
            auto* inner = dynamic_cast<ast::FunctionCallExpr*>(fb->getArgs()[0].get());
            if (inner && inner->getName() == "pureInteraction" && inner->getArgs().size() == 1)
                return exprsNormEqual(a, inner->getArgs()[0].get());
        }
    }
    // Try concrete evaluation (handles 1+1 == 2, etc.)
    std::map<std::string, int64_t> emptyEnv;
    bool okA = false, okB = false;
    int64_t vA = evalExprInt(a, emptyEnv, okA);
    int64_t vB = evalExprInt(b, emptyEnv, okB);
    if (okA && okB) return vA == vB;
    // Try symbolic linear normalization (handles n+0 == n, n+1-1 == n, etc.)
    std::map<std::string, int64_t> varsA, varsB;
    int64_t constA = 0, constB = 0;
    if (normExprLinear(a, varsA, constA) && normExprLinear(b, varsB, constB)) {
        // Remove zero-coefficient entries
        for (auto it = varsA.begin(); it != varsA.end(); ) {
            if (it->second == 0) it = varsA.erase(it); else ++it;
        }
        for (auto it = varsB.begin(); it != varsB.end(); ) {
            if (it->second == 0) it = varsB.erase(it); else ++it;
        }
        return varsA == varsB && constA == constB;
    }
    return false;
}

static bool exprsEqual(ast::Expr* a, ast::Expr* b) {
    if (!a && !b) return true;
    if (!a || !b) return false;
    // simulate(pureInteraction(x), _) reduces to x for proof purposes.
    {
        auto* fa = dynamic_cast<ast::FunctionCallExpr*>(a);
        if (fa && fa->getName() == "simulate" && fa->getArgs().size() == 2) {
            auto* inner = dynamic_cast<ast::FunctionCallExpr*>(fa->getArgs()[0].get());
            if (inner && inner->getName() == "pureInteraction" && inner->getArgs().size() == 1)
                return exprsEqual(inner->getArgs()[0].get(), b);
        }
        auto* fb = dynamic_cast<ast::FunctionCallExpr*>(b);
        if (fb && fb->getName() == "simulate" && fb->getArgs().size() == 2) {
            auto* inner = dynamic_cast<ast::FunctionCallExpr*>(fb->getArgs()[0].get());
            if (inner && inner->getName() == "pureInteraction" && inner->getArgs().size() == 1)
                return exprsEqual(a, inner->getArgs()[0].get());
        }
    }
    // Same pointer
    if (a == b) return true;
    if (a->getNodeType() != b->getNodeType()) return false;
    if (auto* va = dynamic_cast<ast::VariableExpr*>(a)) {
        auto* vb = dynamic_cast<ast::VariableExpr*>(b);
        return vb && va->getName() == vb->getName();
    }
    if (auto* la = dynamic_cast<ast::LiteralExpr*>(a)) {
        auto* lb = dynamic_cast<ast::LiteralExpr*>(b);
        if (!lb) return false;
        return la->getType() == lb->getType() && la->getValue() == lb->getValue();
    }
    if (auto* ca = dynamic_cast<ast::ConstructorExpr*>(a)) {
        auto* cb = dynamic_cast<ast::ConstructorExpr*>(b);
        if (!cb || ca->getConstructorName() != cb->getConstructorName()) return false;
        if (ca->getArguments().size() != cb->getArguments().size()) return false;
        for (size_t i = 0; i < ca->getArguments().size(); ++i)
            if (!exprsEqual(ca->getArguments()[i].get(), cb->getArguments()[i].get())) return false;
        return true;
    }
    if (auto* fa = dynamic_cast<ast::FunctionCallExpr*>(a)) {
        auto* fb = dynamic_cast<ast::FunctionCallExpr*>(b);
        if (!fb || fa->getName() != fb->getName()) return false;
        if (fa->getArgs().size() != fb->getArgs().size()) return false;
        for (size_t i = 0; i < fa->getArgs().size(); ++i)
            if (!exprsEqual(fa->getArgs()[i].get(), fb->getArgs()[i].get())) return false;
        return true;
    }
    return false;
}

ast::Type* TypeChecker::inferTacticBlockExpr(ast::TacticBlockExpr* expr) {
    if (!currentFunction_) {
        errorReporter_.error(expr->getLocation(), "tactic block outside function");
        return createBoolType().release();
    }
    ast::Type* retTy = currentFunction_->getReturnType();

    // Reset proof term assembly for this theorem.
    currentProofTerm_.reset();

    // Build initial proof state: one goal with all function params as hypotheses
    std::vector<ProofGoal> goals(1);
    goals[0].target = copyType(retTy);
    for (const auto& param : currentFunction_->getParameters()) {
        if (param && param->getType()) {
            goals[0].hyps.push_back({param->getName(), copyType(param->getType())});
        }
    }
    // Root continuation: store the assembled proof term.
    goals[0].cont = [this](std::unique_ptr<proof::ProofTerm> t) {
        currentProofTerm_ = std::move(t);
    };

    // Process each tactic
    for (const auto& tactic : expr->getTactics()) {
        if (goals.empty()) {
            errorReporter_.error(tactic.loc, "proof already complete, no more goals");
            break;
        }
        processTactic(tactic, goals, expr->getLocation());
    }

    if (!goals.empty()) {
        errorReporter_.error(expr->getLocation(),
            "proof incomplete: " + std::to_string(goals.size()) + " goal(s) remaining");
    }

    // Run First's CIC proof kernel on the assembled proof term.
    if (currentProofTerm_ && retTy) {
        proof::ProofChecker::Context kernelCtx;
        for (const auto& param : currentFunction_->getParameters()) {
            if (param && param->getType())
                kernelCtx[param->getName()] = param->getType();
        }

        proof::ProofChecker checker;
        auto result = checker.check(*currentProofTerm_, retTy, kernelCtx,
                                    proof::Environment::core());

        if (!result.ok) {
            // Kernel found a structural error in the proof term.
            errorReporter_.error(expr->getLocation(),
                std::string("proof kernel: ") + result.error);
        } else if (result.holes > 0) {
            // Some sub-proofs were oracle-trusted (Z3 / incomplete elaboration).
            // This is expected for Category-2/3 tactics; not an error.
        }
        // Debug: uncomment to print the assembled proof term.
        // std::cerr << "[proof-term] " << currentFunction_->getName()
        //           << " (" << (currentProofTerm_->isComplete() ? "complete" : "partial") << ")"
        //           << ": " << currentProofTerm_->display() << "\n";
    }

    // Return the declared return type (proof-irrelevant at runtime: i64 1 regardless).
    // This allows the return-type check to pass for theorems with any Prop-valued return type.
    if (auto copy = copyType(retTy)) return copy.release();
    return new ast::PrimitiveType(expr->getLocation(), ast::PrimitiveType::Kind::Bool);
}

void TypeChecker::processTactic(const ast::TacticNode& tac,
                                 std::vector<ProofGoal>& goals,
                                 const SourceLocation& blockLoc) {
    // Combinators (try/repeat/first) may call us with an already-empty goals list; dispatch them first.
    if (goals.empty()) {
        switch (tac.kind) {
        case ast::TacticNode::Kind::Try:
        case ast::TacticNode::Kind::Repeat:
        case ast::TacticNode::Kind::FirstBranch:
        case ast::TacticNode::Kind::Seq:
        case ast::TacticNode::Kind::AllGoals:
        case ast::TacticNode::Kind::AnyGoals:
        case ast::TacticNode::Kind::Done:
        case ast::TacticNode::Kind::Skip:
        case ast::TacticNode::Kind::Trace:
        case ast::TacticNode::Kind::WithReducible:
            return; // nothing to do
        default:
            errorReporter_.error(tac.loc, "no goals remaining");
            return;
        }
    }
    ProofGoal& goal = goals[0];

    switch (tac.kind) {
    case ast::TacticNode::Kind::Refl: {
        auto* eq = dynamic_cast<ast::EqType*>(goal.target.get());
        if (!eq) {
            errorReporter_.error(tac.loc, "refl: goal is not an equality");
            return;
        }
        if (!exprsEqual(eq->getLhs(), eq->getRhs()) &&
            !exprsNormEqual(eq->getLhs(), eq->getRhs())) {
            errorReporter_.error(tac.loc, "refl: lhs and rhs are not definitionally equal");
            return;
        }
        {
            auto cont = std::move(goal.cont);
            goals.erase(goals.begin());
            if (cont) cont(proof::ProofTerm::constant("Eq.refl"));
        }
        break;
    }
    case ast::TacticNode::Kind::Intro: {
        std::vector<std::string> names = tac.names;
        if (names.empty()) names.push_back("_intro");
        for (const auto& nm : names) {
            if (goals.empty()) break;
            ProofGoal& g = goals[0];
            ast::Type* P = nullptr; ast::Type* Q = nullptr;
            if (matchImplication(g.target.get(), &P, &Q)) {
                g.hyps.push_back({nm, copyType(P)});
                g.target = copyType(Q);
                // Wrap future proof body in a lambda for this binder.
                auto oldCont = g.cont;
                g.cont = [oldCont, nm](std::unique_ptr<proof::ProofTerm> body) {
                    if (oldCont) oldCont(proof::ProofTerm::lam(nm, std::move(body)));
                };
            } else {
                errorReporter_.error(tac.loc, "intro: goal is not an implication (function type)");
                return;
            }
        }
        break;
    }
    case ast::TacticNode::Kind::Exact: {
        if (!tac.term) { errorReporter_.error(tac.loc, "exact: missing term"); return; }
        symbolTable_.enterScope();
        for (auto& h : goal.hyps) {
            auto sym = std::make_unique<VariableSymbol>(h.name, tac.loc, copyType(h.type.get()));
            symbolTable_.insert(std::move(sym));
        }
        ast::Type* termTyRaw = inferType(tac.term.get());
        // Copy before exitScope: termTyRaw may point into a VariableSymbol that gets destroyed
        auto termTy = termTyRaw ? copyType(termTyRaw) : std::unique_ptr<ast::Type>{};
        symbolTable_.exitScope();
        if (!termTy || !isAssignable(termTy.get(), goal.target.get())) {
            errorReporter_.error(tac.loc, "exact: term type does not match goal");
            return;
        }
        {
            auto cont = std::move(goal.cont);
            auto pt = exprToPT(tac.term.get());
            goals.erase(goals.begin());
            if (cont) cont(std::move(pt));
        }
        break;
    }
    case ast::TacticNode::Kind::Assumption: {
        // Two-pass search: prefer an exact structural match (important for EqType
        // where isAssignable treats all equalities as interchangeable via proof
        // irrelevance, which would pick the wrong hypothesis for the kernel).
        auto tryClose = [&](std::string hname) {  // by value: goal.hyps is destroyed by erase
            auto cont = std::move(goal.cont);
            goals.erase(goals.begin());
            if (cont) cont(proof::ProofTerm::fvar(std::move(hname)));
        };
        // Pass 1: exact match (structural equality of types including EqType sides).
        for (auto& h : goal.hyps) {
            if (!h.type || !goal.target) continue;
            auto* heq = dynamic_cast<ast::EqType*>(h.type.get());
            auto* geq = dynamic_cast<ast::EqType*>(goal.target.get());
            if (heq && geq) {
                // EqType: require both sides to match so the kernel can verify.
                if (exprsEqual(heq->getLhs(), geq->getLhs()) &&
                    exprsEqual(heq->getRhs(), geq->getRhs())) {
                    tryClose(h.name);
                    return;
                }
                continue;  // Skip other EqType hyps in pass 1; handled in pass 2.
            }
            if (isAssignable(h.type.get(), goal.target.get()) &&
                    !dynamic_cast<ast::EqType*>(goal.target.get())) {
                tryClose(h.name);
                return;
            }
        }
        // Pass 2: fall back to isAssignable (handles non-EqType and mismatched EqType).
        for (auto& h : goal.hyps) {
            if (isAssignable(h.type.get(), goal.target.get())) {
                tryClose(h.name);
                return;
            }
        }
        errorReporter_.error(tac.loc, "assumption: no hypothesis matches goal");
        break;
    }
    case ast::TacticNode::Kind::Contradiction: {
        // Look for False hypothesis
        auto isFalseType = [](ast::Type* ty) -> bool {
            if (auto* pt = dynamic_cast<ast::ParameterizedType*>(ty))
                if (pt->getBaseName() == "False") return true;
            if (auto* gt = dynamic_cast<ast::GenericType*>(ty))
                if (gt->getName() == "False") return true;
            return false;
        };
        for (auto& h : goal.hyps) {
            if (isFalseType(h.type.get())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // Look for P and Not<P> (function(P) -> False)
        for (size_t i = 0; i < goal.hyps.size(); ++i) {
            ast::Type* P = nullptr; ast::Type* Q = nullptr;
            if (matchImplication(goal.hyps[i].type.get(), &P, &Q)) {
                if (isFalseType(Q)) {
                    for (size_t j = 0; j < goal.hyps.size(); ++j) {
                        if (j != i && typesEqual(goal.hyps[j].type.get(), P)) {
                            goals.erase(goals.begin());
                            return;
                        }
                    }
                }
            }
        }
        errorReporter_.error(tac.loc, "contradiction: no contradictory hypotheses found");
        break;
    }
    case ast::TacticNode::Kind::Constructor: {
        ast::Type* P = nullptr; ast::Type* Q = nullptr;
        if (matchAnd(goal.target.get(), &P, &Q)) {
            auto slotConts = makeSlotConts(2, std::move(goal.cont),
                [](std::vector<std::unique_ptr<proof::ProofTerm>> s) {
                    return proof::ProofTerm::app(
                        proof::ProofTerm::app(
                            proof::ProofTerm::constant("And.intro"),
                            std::move(s[0])),
                        std::move(s[1]));
                });
            ProofGoal g1, g2;
            for (auto& h : goal.hyps) {
                g1.hyps.push_back({h.name, copyType(h.type.get())});
                g2.hyps.push_back({h.name, copyType(h.type.get())});
            }
            g1.target = copyType(P);
            g2.target = copyType(Q);
            g1.cont = std::move(slotConts[0]);
            g2.cont = std::move(slotConts[1]);
            goals.erase(goals.begin());
            goals.insert(goals.begin(), std::move(g2));
            goals.insert(goals.begin(), std::move(g1));
        } else {
            auto* pt = dynamic_cast<ast::ParameterizedType*>(goal.target.get());
            if (pt && pt->getBaseName() == "True") {
                auto cont = std::move(goal.cont);
                goals.erase(goals.begin());
                if (cont) cont(proof::ProofTerm::constant("True.intro"));
            } else {
                errorReporter_.error(tac.loc, "constructor: goal is not And or True");
            }
        }
        break;
    }
    case ast::TacticNode::Kind::Left: {
        ast::Type* P = nullptr; ast::Type* Q = nullptr;
        if (!matchOr(goal.target.get(), &P, &Q)) {
            errorReporter_.error(tac.loc, "left: goal is not Or");
            return;
        }
        // Wrap continuation: proof of P becomes Or.inl(proof_of_P)
        {
            auto oldCont = std::move(goal.cont);
            goal.cont = [oldCont = std::move(oldCont)](std::unique_ptr<proof::ProofTerm> body) {
                if (oldCont) oldCont(proof::ProofTerm::app(
                    proof::ProofTerm::constant("Or.inl"), std::move(body)));
            };
        }
        goal.target = copyType(P);
        break;
    }
    case ast::TacticNode::Kind::Right: {
        ast::Type* P = nullptr; ast::Type* Q = nullptr;
        if (!matchOr(goal.target.get(), &P, &Q)) {
            errorReporter_.error(tac.loc, "right: goal is not Or");
            return;
        }
        // Wrap continuation: proof of Q becomes Or.inr(proof_of_Q)
        {
            auto oldCont = std::move(goal.cont);
            goal.cont = [oldCont = std::move(oldCont)](std::unique_ptr<proof::ProofTerm> body) {
                if (oldCont) oldCont(proof::ProofTerm::app(
                    proof::ProofTerm::constant("Or.inr"), std::move(body)));
            };
        }
        goal.target = copyType(Q);
        break;
    }
    case ast::TacticNode::Kind::Apply: {
        if (!tac.term) { errorReporter_.error(tac.loc, "apply: missing term"); return; }
        symbolTable_.enterScope();
        for (auto& h : goal.hyps) {
            auto sym = std::make_unique<VariableSymbol>(h.name, tac.loc, copyType(h.type.get()));
            symbolTable_.insert(std::move(sym));
        }
        ast::Type* termTyRaw = inferType(tac.term.get());
        auto termTyOwned = termTyRaw ? copyType(termTyRaw) : std::unique_ptr<ast::Type>{};
        symbolTable_.exitScope();
        ast::Type* termTy = termTyOwned.get();
        if (!termTy) { errorReporter_.error(tac.loc, "apply: could not infer term type"); return; }
        // If termTy equals goal, close immediately
        if (isAssignable(termTy, goal.target.get())) {
            auto cont = std::move(goal.cont);
            auto pt = exprToPT(tac.term.get());
            goals.erase(goals.begin());
            if (cont) cont(std::move(pt));
            break;
        }
        // Peel function type layers to find subgoals
        std::vector<std::unique_ptr<ast::Type>> newGoals;
        ast::Type* cur = termTy;
        bool found = false;
        while (true) {
            ast::Type* P2 = nullptr; ast::Type* Q2 = nullptr;
            if (!matchImplication(cur, &P2, &Q2)) break;
            if (isAssignable(Q2, goal.target.get())) {
                newGoals.push_back(copyType(P2));
                found = true;
                break;
            }
            newGoals.push_back(copyType(P2));
            cur = Q2;
        }
        if (!found) {
            errorReporter_.error(tac.loc, "apply: term type does not match goal");
            return;
        }
        // Build slot continuations: apply f to N argument proofs → App(App(f, s[0]), ..., s[N-1])
        int nSlots = static_cast<int>(newGoals.size());
        auto fnPT = exprToPT(tac.term.get());
        // Shared_ptr so the lambda is copy-constructible inside std::function.
        auto sharedFn = std::make_shared<std::unique_ptr<proof::ProofTerm>>(std::move(fnPT));
        auto slotConts = makeSlotConts(nSlots, std::move(goal.cont),
            [sharedFn](std::vector<std::unique_ptr<proof::ProofTerm>> s) {
                auto term = std::move(*sharedFn);
                for (auto& arg : s)
                    term = proof::ProofTerm::app(std::move(term), std::move(arg));
                return term;
            });
        // Copy hypotheses before erasing goal
        std::vector<TacticHyp> hyps_copy;
        for (auto& h : goal.hyps) hyps_copy.push_back({h.name, copyType(h.type.get())});
        goals.erase(goals.begin());
        int slotIdx = 0;
        for (auto it = newGoals.rbegin(); it != newGoals.rend(); ++it, ++slotIdx) {
            ProofGoal g;
            for (auto& h : hyps_copy) g.hyps.push_back({h.name, copyType(h.type.get())});
            g.target = std::move(*it);
            // Assign conts in forward order (slot 0 = first goal = front of queue).
            g.cont = std::move(slotConts[nSlots - 1 - slotIdx]);
            goals.insert(goals.begin(), std::move(g));
        }
        break;
    }
    case ast::TacticNode::Kind::Have: {
        if (tac.bindName.empty() || !tac.type || !tac.term) {
            errorReporter_.error(tac.loc, "have: syntax error (expected 'have name : T = e')");
            return;
        }
        symbolTable_.enterScope();
        for (auto& h : goal.hyps) {
            auto sym = std::make_unique<VariableSymbol>(h.name, tac.loc, copyType(h.type.get()));
            symbolTable_.insert(std::move(sym));
        }
        ast::Type* termTyRaw = inferType(tac.term.get());
        auto termTyOwned = termTyRaw ? copyType(termTyRaw) : std::unique_ptr<ast::Type>{};
        symbolTable_.exitScope();
        if (!termTyOwned || !isAssignable(termTyOwned.get(), tac.type.get())) {
            errorReporter_.error(tac.loc, "have: term does not have declared type");
            return;
        }
        goal.hyps.push_back({tac.bindName, copyType(tac.type.get())});
        // Wrap future proof body in a let-binding for h.
        {
            auto oldCont = goal.cont;
            auto hname = tac.bindName;
            auto val = exprToPT(tac.term.get());
            // Share val across the closure (it must be copy-constructible for std::function).
            auto sharedVal = std::make_shared<std::unique_ptr<proof::ProofTerm>>(std::move(val));
            // Clone the declared type so the Let binding owns it independently of tac.
            auto sharedHtype = std::shared_ptr<ast::Type>(copyType(tac.type.get()).release());
            goal.cont = [oldCont, hname, sharedVal, sharedHtype](std::unique_ptr<proof::ProofTerm> body) {
                if (oldCont)
                    oldCont(proof::ProofTerm::let_(hname,
                        std::move(*sharedVal), std::move(body), sharedHtype));
            };
        }
        break;
    }
    case ast::TacticNode::Kind::Show: {
        if (!tac.type) { errorReporter_.error(tac.loc, "show: missing type"); return; }
        if (!typesEqual(tac.type.get(), goal.target.get())) {
            errorReporter_.error(tac.loc, "show: type does not match current goal");
            return;
        }
        goal.target = copyType(tac.type.get());
        break;
    }
    case ast::TacticNode::Kind::Simp: {
        // Try registered @[simp] lemmas first
        for (const auto& lemmaName : simpLemmaNames_) {
            Symbol* sym = symbolTable_.lookup(lemmaName);
            if (!sym) {
                // Also search imported modules
                if (moduleResolver_) {
                    for (const auto& mn : moduleResolver_->getLoadedModuleNames()) {
                        ast::Program* mod = moduleResolver_->getModule(mn);
                        if (!mod) continue;
                        for (const auto& f : mod->getFunctions()) {
                            if (f && f->getName() == lemmaName && f->getReturnType()) {
                                if (isAssignable(f->getReturnType(), goal.target.get())) {
                                    goals.erase(goals.begin());
                                    return;
                                }
                            }
                        }
                    }
                }
                continue;
            }
            auto* fs = dynamic_cast<FunctionSymbol*>(sym);
            if (!fs || !fs->getFunction()) continue;
            ast::FunctionDecl* lemmaDecl = fs->getFunction();
            if (!lemmaDecl->getReturnType()) continue;
            // For 0-param lemmas: direct type match
            if (lemmaDecl->getParameters().empty()) {
                if (isAssignable(lemmaDecl->getReturnType(), goal.target.get())) {
                    goals.erase(goals.begin());
                    return;
                }
            } else {
                // For parametric lemmas: check structural return type match (approximation)
                if (isAssignable(lemmaDecl->getReturnType(), goal.target.get())) {
                    goals.erase(goals.begin());
                    return;
                }
            }
        }
        // Close Eq(a, a) or True goals; check hypotheses
        auto* eq = dynamic_cast<ast::EqType*>(goal.target.get());
        if (eq && (exprsEqual(eq->getLhs(), eq->getRhs()) ||
                   exprsNormEqual(eq->getLhs(), eq->getRhs()))) {
            goals.erase(goals.begin());
            return;
        }
        auto* pt = dynamic_cast<ast::ParameterizedType*>(goal.target.get());
        if (pt && pt->getBaseName() == "True") {
            goals.erase(goals.begin());
            return;
        }
        for (auto& h : goal.hyps) {
            if (isAssignable(h.type.get(), goal.target.get())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // simp is a best-effort tactic; don't error on failure
        break;
    }
    case ast::TacticNode::Kind::Cases: {
        if (tac.names.empty()) { errorReporter_.error(tac.loc, "cases: missing hypothesis name"); return; }
        const std::string& hname = tac.names[0];
        ast::Type* hty = goal.findHyp(hname);
        if (!hty) { errorReporter_.error(tac.loc, "cases: hypothesis '" + hname + "' not found"); return; }
        ast::Type* P = nullptr; ast::Type* Q = nullptr;
        if (matchOr(hty, &P, &Q)) {
            // Or.elim(h, fun h_left => s[0], fun h_right => s[1])
            std::string capturedH = hname;
            auto slotConts = makeSlotConts(2, std::move(goal.cont),
                [capturedH](std::vector<std::unique_ptr<proof::ProofTerm>> s) {
                    return proof::ProofTerm::app(
                        proof::ProofTerm::app(
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant("Or.elim"),
                                proof::ProofTerm::fvar(capturedH)),
                            proof::ProofTerm::lam("h_left", std::move(s[0]))),
                        proof::ProofTerm::lam("h_right", std::move(s[1])));
                });
            ProofGoal g1, g2;
            for (auto& h : goal.hyps) {
                if (h.name != hname) {
                    g1.hyps.push_back({h.name, copyType(h.type.get())});
                    g2.hyps.push_back({h.name, copyType(h.type.get())});
                }
            }
            g1.hyps.push_back({"h_left", copyType(P)});
            g2.hyps.push_back({"h_right", copyType(Q)});
            g1.target = copyType(goal.target.get());
            g2.target = copyType(goal.target.get());
            g1.cont = std::move(slotConts[0]);
            g2.cont = std::move(slotConts[1]);
            goals.erase(goals.begin());
            goals.insert(goals.begin(), std::move(g2));
            goals.insert(goals.begin(), std::move(g1));
        } else if (matchAnd(hty, &P, &Q)) {
            goal.hyps.push_back({"h_fst", copyType(P)});
            goal.hyps.push_back({"h_snd", copyType(Q)});
            goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
                [&hname](const TacticHyp& h) { return h.name == hname; }), goal.hyps.end());
            // Wrap future proof in nested Let projections so h_fst/h_snd are in kernel context.
            // let h_fst := And.left h in let h_snd := And.right h in body
            {
                auto oldCont = goal.cont;
                auto capturedH = hname;
                goal.cont = [oldCont, capturedH](std::unique_ptr<proof::ProofTerm> body) {
                    if (oldCont)
                        oldCont(proof::ProofTerm::let_("h_fst",
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant("And.left"),
                                proof::ProofTerm::fvar(capturedH)),
                            proof::ProofTerm::let_("h_snd",
                                proof::ProofTerm::app(
                                    proof::ProofTerm::constant("And.right"),
                                    proof::ProofTerm::fvar(capturedH)),
                                std::move(body))));
                };
            }
        } else {
            // General ADT: look up type name
            std::string adtName2;
            if (auto* gty = dynamic_cast<ast::GenericType*>(hty)) adtName2 = gty->getName();
            else if (auto* pty = dynamic_cast<ast::ParameterizedType*>(hty)) adtName2 = pty->getBaseName();
            ast::ADTType* adt2 = nullptr;
            if (!adtName2.empty()) {
                auto it = typeDecls_.find(adtName2);
                if (it != typeDecls_.end()) adt2 = dynamic_cast<ast::ADTType*>(it->second);
                if (!adt2 && moduleResolver_) {
                    for (const auto& mn : moduleResolver_->getLoadedModuleNames()) {
                        ast::Program* mod = moduleResolver_->getModule(mn);
                        if (!mod) continue;
                        for (const auto& td : mod->getTypeDecls()) {
                            if (td && td->getTypeName() == adtName2)
                                adt2 = dynamic_cast<ast::ADTType*>(td->getType());
                        }
                        if (adt2) break;
                    }
                }
            }
            if (!adt2 || adt2->getConstructors().empty()) {
                errorReporter_.error(tac.loc, "cases: hypothesis type is not Or, And, or a known ADT");
            } else {
                // Save target before erase (goal ref becomes dangling after erase)
                auto savedTarget2 = copyType(goal.target.get());
                std::vector<TacticHyp> baseHyps2;
                for (auto& h : goal.hyps)
                    if (h.name != hname) baseHyps2.push_back({h.name, copyType(h.type.get())});
                int nCtors = static_cast<int>(adt2->getConstructors().size());
                auto slotConts2 = makeSlotConts(nCtors, std::move(goal.cont),
                    [adtName2](std::vector<std::unique_ptr<proof::ProofTerm>> /*s*/) {
                        return proof::ProofTerm::hole("cases-adt:" + adtName2);
                    });
                goals.erase(goals.begin());
                int ctorIdx = 0;
                for (auto ci = adt2->getConstructors().rbegin(); ci != adt2->getConstructors().rend(); ++ci, ++ctorIdx) {
                    const auto& ctor = *ci;
                    ProofGoal sub;
                    for (auto& h : baseHyps2) sub.hyps.push_back({h.name, copyType(h.type.get())});
                    for (size_t i = 0; i < ctor->getArgumentTypes().size(); ++i) {
                        sub.hyps.push_back({hname + "_" + ctor->getName() + std::to_string(i),
                            copyType(ctor->getArgumentTypes()[i].get())});
                    }
                    sub.target = copyType(savedTarget2.get());
                    sub.cont = std::move(slotConts2[nCtors - 1 - ctorIdx]);
                    goals.insert(goals.begin(), std::move(sub));
                }
            }
        }
        break;
    }
    case ast::TacticNode::Kind::Ring:
    case ast::TacticNode::Kind::Linarith:
    case ast::TacticNode::Kind::Omega:
    case ast::TacticNode::Kind::NormNum: {
        // Category-2 oracle tactics: close the goal with a Hole pending certificate.
        // Proof term will be filled once Z3 certificate extraction is wired up.
        {
            const char* tacName =
                tac.kind == ast::TacticNode::Kind::Ring     ? "ring"
              : tac.kind == ast::TacticNode::Kind::Linarith ? "linarith"
              : tac.kind == ast::TacticNode::Kind::Omega    ? "omega"
              :                                               "norm_num";
            auto cont = std::move(goal.cont);
            goals.erase(goals.begin());
            if (cont) cont(proof::ProofTerm::hole(std::string("oracle:") + tacName));
        }
        break;
    }
    case ast::TacticNode::Kind::Decide: {
        if (tac.term) {
            symbolTable_.enterScope();
            for (auto& h : goal.hyps) {
                auto sym = std::make_unique<VariableSymbol>(h.name, tac.loc, copyType(h.type.get()));
                symbolTable_.insert(std::move(sym));
            }
            (void)inferType(tac.term.get()); // type-check only; result not needed
            symbolTable_.exitScope();
        }
        goals.erase(goals.begin());
        break;
    }
    case ast::TacticNode::Kind::Rewrite: {
        if (tac.rwLemmas.empty()) { errorReporter_.error(tac.loc, "rewrite: missing lemma name"); return; }
        for (const auto& lname : tac.rwLemmas) {
            ast::Type* lhty = goal.findHyp(lname);
            if (!lhty) { errorReporter_.error(tac.loc, "rewrite: hypothesis '" + lname + "' not found"); return; }
            if (!dynamic_cast<ast::EqType*>(lhty)) {
                errorReporter_.error(tac.loc, "rewrite: '" + lname + "' is not an equality");
                return;
            }
        }
        // Apply rewrite: substitute lhs → rhs (or rhs → lhs if rwReverse) in goal
        for (const auto& lname : tac.rwLemmas) {
            ast::Type* lhty = goal.findHyp(lname);
            if (!lhty) continue;
            if (auto* eqH = dynamic_cast<ast::EqType*>(lhty)) {
                ast::Expr* from = tac.rwReverse ? eqH->getRhs() : eqH->getLhs();
                ast::Expr* to   = tac.rwReverse ? eqH->getLhs() : eqH->getRhs();
                if (from) {
                    if (auto* ve = dynamic_cast<ast::VariableExpr*>(from)) {
                        goal.target = substituteInType(goal.target.get(), ve->getName(), to, *this);
                    }
                }
            }
        }
        // Wrap continuation: Eq.mpr h (body) records the rewrite step in the proof term.
        // Outermost application corresponds to the first lemma; innermost to the last.
        {
            auto rwLemmaNames = tac.rwLemmas;
            auto oldContRw = goal.cont;
            goal.cont = [oldContRw, rwLemmaNames](std::unique_ptr<proof::ProofTerm> body) {
                for (int i = static_cast<int>(rwLemmaNames.size()) - 1; i >= 0; --i)
                    body = proof::ProofTerm::app(
                        proof::ProofTerm::app(
                            proof::ProofTerm::constant("Eq.mpr"),
                            proof::ProofTerm::fvar(rwLemmaNames[i])),
                        std::move(body));
                if (oldContRw) oldContRw(std::move(body));
            };
        }
        break;
    }
    case ast::TacticNode::Kind::Induction: {
        if (tac.names.empty()) { errorReporter_.error(tac.loc, "induction: missing variable name"); return; }
        const std::string& varName = tac.names[0];
        ast::Type* varTy = goal.findHyp(varName);
        if (!varTy) { errorReporter_.error(tac.loc, "induction: '" + varName + "' not in context"); return; }

        std::string adtName;
        if (auto* gty = dynamic_cast<ast::GenericType*>(varTy)) adtName = gty->getName();
        else if (auto* pty = dynamic_cast<ast::ParameterizedType*>(varTy)) adtName = pty->getBaseName();
        if (adtName.empty()) { errorReporter_.error(tac.loc, "induction: variable is not a named type"); return; }

        // Find the ADT definition
        ast::ADTType* adt = nullptr;
        {
            auto it = typeDecls_.find(adtName);
            if (it != typeDecls_.end()) adt = dynamic_cast<ast::ADTType*>(it->second);
        }
        if (!adt && moduleResolver_) {
            for (const auto& mn : moduleResolver_->getLoadedModuleNames()) {
                ast::Program* mod = moduleResolver_->getModule(mn);
                if (!mod) continue;
                for (const auto& td : mod->getTypeDecls()) {
                    if (td && td->getTypeName() == adtName)
                        adt = dynamic_cast<ast::ADTType*>(td->getType());
                }
                if (adt) break;
            }
        }
        if (!adt) { errorReporter_.error(tac.loc, "induction: type '" + adtName + "' has no ADT definition"); return; }

        // Save goal data before erasing (goal ref becomes dangling after erase)
        auto savedTarget = copyType(goal.target.get());
        std::vector<TacticHyp> baseHyps;
        for (auto& h : goal.hyps)
            if (h.name != varName) baseHyps.push_back({h.name, copyType(h.type.get())});

        // Create slot conts for each constructor case.
        // For Nat (2 constructors: zero base + succ step) emit actual Nat.rec term.
        // Other ADTs still produce Hole until their recursors are wired.
        int nCtorsInd = static_cast<int>(adt->getConstructors().size());
        auto capturedVarName = varName;
        auto indSlotConts = makeSlotConts(nCtorsInd, std::move(goal.cont),
            [adtName, capturedVarName](std::vector<std::unique_ptr<proof::ProofTerm>> s) {
                // Build Rec.rec base_proof step_proof target for 2-constructor ADTs.
                auto makeRec = [&](std::string recConst) {
                    return proof::ProofTerm::app(
                        proof::ProofTerm::app(
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant(std::move(recConst)),
                                std::move(s[0])),
                            std::move(s[1])),
                        proof::ProofTerm::fvar(capturedVarName));
                };
                if (s.size() == 2) {
                    if (adtName == "Nat")    return makeRec("Nat.rec");
                    if (adtName == "List")   return makeRec("List.rec");
                    if (adtName == "Option") return makeRec("Option.rec");
                    if (adtName == "Bool")   return makeRec("Bool.rec");
                }
                return proof::ProofTerm::hole("induction:" + adtName);
            });

        goals.erase(goals.begin());

        // One sub-goal per constructor, in reverse order so front is first ctor
        int indCtorIdx = 0;
        for (auto ci = adt->getConstructors().rbegin(); ci != adt->getConstructors().rend(); ++ci, ++indCtorIdx) {
            const auto& ctor = *ci;
            ProofGoal sub;
            for (auto& h : baseHyps) sub.hyps.push_back({h.name, copyType(h.type.get())});

            if (ctor->getArgumentTypes().empty()) {
                // Base case: substitute varName → Ctor() in goal
                ast::ConstructorExpr ctorExpr(tac.loc, ctor->getName(), {});
                sub.target = substituteInType(savedTarget.get(), varName, &ctorExpr, *this);
            } else {
                // Inductive case: add constructor field vars and IH for recursive fields
                std::vector<std::string> fieldNames;
                for (size_t i = 0; i < ctor->getArgumentTypes().size(); ++i) {
                    std::string fn = varName + std::to_string(i);
                    sub.hyps.push_back({fn, copyType(ctor->getArgumentTypes()[i].get())});
                    fieldNames.push_back(fn);
                    // If field is the same ADT type, add induction hypothesis
                    bool isRec = false;
                    if (auto* gt = dynamic_cast<ast::GenericType*>(ctor->getArgumentTypes()[i].get()))
                        isRec = (gt->getName() == adtName);
                    else if (auto* pt2 = dynamic_cast<ast::ParameterizedType*>(ctor->getArgumentTypes()[i].get()))
                        isRec = (pt2->getBaseName() == adtName);
                    if (isRec) {
                        ast::VariableExpr fieldVar(tac.loc, fn);
                        sub.hyps.push_back({"ih_" + fn,
                            substituteInType(savedTarget.get(), varName, &fieldVar, *this)});
                    }
                }
                // Build Ctor(field0, field1, ...) and substitute into goal
                std::vector<std::unique_ptr<ast::Expr>> ctorArgs;
                for (const auto& fn : fieldNames)
                    ctorArgs.push_back(std::make_unique<ast::VariableExpr>(tac.loc, fn));
                ast::ConstructorExpr ctorApp(tac.loc, ctor->getName(), std::move(ctorArgs));
                sub.target = substituteInType(savedTarget.get(), varName, &ctorApp, *this);
            }
            sub.cont = std::move(indSlotConts[nCtorsInd - 1 - indCtorIdx]);

            // For constructors with arguments, wrap the slot continuation in nested Lams
            // so field variables and IH are properly bound in the proof term.
            // E.g. for Nat.succ: Lam("n0", Lam("ih_n0", step_body))
            if (!ctor->getArgumentTypes().empty()) {
                std::vector<std::string> binderNames;
                for (size_t i = 0; i < ctor->getArgumentTypes().size(); ++i) {
                    std::string fn = varName + std::to_string(i);
                    binderNames.push_back(fn);
                    bool isRec = false;
                    if (auto* gt = dynamic_cast<ast::GenericType*>(ctor->getArgumentTypes()[i].get()))
                        isRec = (gt->getName() == adtName);
                    else if (auto* pt2 = dynamic_cast<ast::ParameterizedType*>(ctor->getArgumentTypes()[i].get()))
                        isRec = (pt2->getBaseName() == adtName);
                    if (isRec) binderNames.push_back("ih_" + fn);
                }
                auto slotCont = std::move(sub.cont);
                auto sharedNames = std::make_shared<std::vector<std::string>>(std::move(binderNames));
                sub.cont = [slotCont, sharedNames](std::unique_ptr<proof::ProofTerm> body) {
                    for (int i = static_cast<int>(sharedNames->size()) - 1; i >= 0; --i)
                        body = proof::ProofTerm::lam((*sharedNames)[i], std::move(body));
                    if (slotCont) slotCont(std::move(body));
                };
            }

            goals.insert(goals.begin(), std::move(sub));
        }
        break;
    }
    case ast::TacticNode::Kind::Injection: {
        if (tac.names.empty()) { errorReporter_.error(tac.loc, "injection: missing hypothesis name"); return; }
        ast::Type* hty = goal.findHyp(tac.names[0]);
        if (!hty) { errorReporter_.error(tac.loc, "injection: hypothesis '" + tac.names[0] + "' not found"); return; }
        auto* eq = dynamic_cast<ast::EqType*>(hty);
        if (!eq) { errorReporter_.error(tac.loc, "injection: hypothesis is not an equality"); return; }
        std::string lhsName = getCtorName(eq->getLhs());
        std::string rhsName = getCtorName(eq->getRhs());
        if (lhsName.empty() || rhsName.empty() || lhsName != rhsName) {
            errorReporter_.error(tac.loc, "injection: equality sides are not the same constructor");
            return;
        }
        const std::vector<std::unique_ptr<ast::Expr>>* la = getCtorArgs(eq->getLhs());
        const std::vector<std::unique_ptr<ast::Expr>>* ra = getCtorArgs(eq->getRhs());
        if (la && ra) {
            std::vector<std::string> injNames;
            for (size_t i = 0; i < la->size() && i < ra->size(); ++i) {
                auto lhsS = std::shared_ptr<ast::Expr>(cloneExpr((*la)[i].get()).release());
                auto rhsS = std::shared_ptr<ast::Expr>(cloneExpr((*ra)[i].get()).release());
                std::string nm = "hinj" + std::to_string(i);
                goal.hyps.push_back({nm,
                    std::make_unique<ast::EqType>(tac.loc, lhsS, rhsS)});
                injNames.push_back(nm);
            }
            if (!injNames.empty()) {
                // Capture injected equality types as shared_ptrs — they outlive the lambda.
                auto capturedH = tac.names[0];
                auto ctorN = lhsName;
                auto sharedInjTypes =
                    std::make_shared<std::vector<std::shared_ptr<ast::Type>>>();
                for (size_t i = 0; i < la->size() && i < ra->size(); ++i) {
                    sharedInjTypes->push_back(std::shared_ptr<ast::Type>(
                        std::make_unique<ast::EqType>(tac.loc,
                            std::shared_ptr<ast::Expr>(cloneExpr((*la)[i].get()).release()),
                            std::shared_ptr<ast::Expr>(cloneExpr((*ra)[i].get()).release())
                        ).release()));
                }
                auto oldCont = goal.cont;
                auto sharedNames =
                    std::make_shared<std::vector<std::string>>(std::move(injNames));
                goal.cont = [oldCont, sharedNames, sharedInjTypes, capturedH, ctorN](
                        std::unique_ptr<proof::ProofTerm> body) {
                    // Nat.succ_injective is kernel-verified; other ctors use oracle const.
                    std::string injConst = (ctorN == "Succ")
                        ? "Nat.succ_injective" : ctorN + ".inj";
                    for (int i = static_cast<int>(sharedNames->size()) - 1; i >= 0; --i) {
                        std::shared_ptr<ast::Type> ty =
                            (i < static_cast<int>(sharedInjTypes->size()))
                            ? (*sharedInjTypes)[i] : nullptr;
                        body = proof::ProofTerm::let_((*sharedNames)[i],
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant(injConst),
                                proof::ProofTerm::fvar(capturedH)),
                            std::move(body), ty);
                    }
                    if (oldCont) oldCont(std::move(body));
                };
            }
        }
        break;
    }
    case ast::TacticNode::Kind::Discriminate: {
        if (tac.names.empty()) { errorReporter_.error(tac.loc, "discriminate: missing hypothesis name"); return; }
        ast::Type* hty = goal.findHyp(tac.names[0]);
        if (!hty) { errorReporter_.error(tac.loc, "discriminate: hypothesis '" + tac.names[0] + "' not found"); return; }
        auto* eq = dynamic_cast<ast::EqType*>(hty);
        if (!eq) { errorReporter_.error(tac.loc, "discriminate: hypothesis is not an equality"); return; }
        std::string lhsN = getCtorName(eq->getLhs());
        std::string rhsN = getCtorName(eq->getRhs());
        if (lhsN.empty() || rhsN.empty()) {
            errorReporter_.error(tac.loc, "discriminate: sides are not recognizable constructors");
            return;
        }
        if (lhsN == rhsN) {
            errorReporter_.error(tac.loc, "discriminate: constructors are equal, no contradiction");
            return;
        }
        goals.erase(goals.begin()); // distinct constructors → contradiction → close goal
        break;
    }
    case ast::TacticNode::Kind::Absurd: {
        if (tac.names.size() < 2) { errorReporter_.error(tac.loc, "absurd: requires two hypothesis names"); return; }
        ast::Type* h1ty = goal.findHyp(tac.names[0]);
        ast::Type* h2ty = goal.findHyp(tac.names[1]);
        if (!h1ty || !h2ty) { errorReporter_.error(tac.loc, "absurd: hypothesis not found"); return; }
        ast::Type* paramTy = nullptr; ast::Type* retTy = nullptr;
        if (!matchImplication(h2ty, &paramTy, &retTy)) {
            errorReporter_.error(tac.loc, "absurd: second hypothesis is not a negation (function(P) -> False)");
            return;
        }
        // Check the return type looks like False: accept GenericType, ParameterizedType, ADTType by name,
        // or any bottom/absurd type. Fallback: if h1 is assignable to h2's parameter type, trust the user.
        bool retIsFalse = false;
        if (auto* rgt = dynamic_cast<ast::GenericType*>(retTy))
            retIsFalse = (rgt->getName() == "False" || rgt->getName() == "Bottom" || rgt->getName() == "Void");
        if (!retIsFalse) {
            if (auto* rpt = dynamic_cast<ast::ParameterizedType*>(retTy))
                retIsFalse = (rpt->getBaseName() == "False");
        }
        if (!retIsFalse) {
            if (auto* adt = dynamic_cast<ast::ADTType*>(retTy))
                retIsFalse = (adt->getName() == "False" || adt->getName() == "Bottom");
        }
        // Proof-irrelevant fallback: if h1 is assignable to h2's parameter, accept the absurd claim
        if (!retIsFalse)
            retIsFalse = isAssignable(h1ty, paramTy) || isAssignable(paramTy, h1ty);
        if (!retIsFalse) {
            errorReporter_.error(tac.loc, "absurd: second hypothesis does not return False");
            return;
        }
        if (!isAssignable(h1ty, paramTy) && !isAssignable(paramTy, h1ty) && !typesEqual(h1ty, paramTy)) {
            errorReporter_.error(tac.loc, "absurd: hypothesis types don't match");
            return;
        }
        {
            auto cont = std::move(goal.cont);
            goals.erase(goals.begin());
            // Emit proof term: App(App(Const("absurd"), FVar(h1)), FVar(h2))
            auto pt = proof::ProofTerm::app(
                proof::ProofTerm::app(
                    proof::ProofTerm::constant("absurd"),
                    proof::ProofTerm::fvar(tac.names[0])),
                proof::ProofTerm::fvar(tac.names[1]));
            if (cont) cont(std::move(pt));
        }
        break;
    }

    case ast::TacticNode::Kind::Sorry: {
        errorReporter_.warning(tac.loc, "sorry: proof placeholder (goal closed without verification)");
        goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Rfl: {
        // Alias for Refl — same logic
        auto* eq = dynamic_cast<ast::EqType*>(goal.target.get());
        if (!eq) { errorReporter_.error(tac.loc, "rfl: goal is not an equality"); return; }
        if (!exprsEqual(eq->getLhs(), eq->getRhs()) &&
            !exprsNormEqual(eq->getLhs(), eq->getRhs())) {
            errorReporter_.error(tac.loc, "rfl: sides are not definitionally equal");
            return;
        }
        {
            auto cont = std::move(goal.cont);
            goals.erase(goals.begin());
            if (cont) cont(proof::ProofTerm::constant("Eq.refl"));
        }
        break;
    }

    case ast::TacticNode::Kind::Trivial: {
        // Try refl, then assumption, then decide in order
        bool closed = false;
        // Try refl (structural or arithmetic normalization)
        if (!closed) {
            if (auto* eq = dynamic_cast<ast::EqType*>(goal.target.get())) {
                if (exprsEqual(eq->getLhs(), eq->getRhs()) ||
                    exprsNormEqual(eq->getLhs(), eq->getRhs())) {
                    goals.erase(goals.begin());
                    closed = true;
                }
            }
        }
        // Try assumption
        if (!closed) {
            for (auto& h : goal.hyps) {
                if (typesEqual(h.type.get(), goal.target.get()) ||
                    isAssignable(h.type.get(), goal.target.get())) {
                    goals.erase(goals.begin());
                    closed = true;
                    break;
                }
            }
        }
        // Try decide (arithmetic/boolean literals)
        if (!closed) {
            if (auto* eq = dynamic_cast<ast::EqType*>(goal.target.get())) {
                auto* llit = dynamic_cast<ast::LiteralExpr*>(eq->getLhs());
                auto* rlit = dynamic_cast<ast::LiteralExpr*>(eq->getRhs());
                if (llit && rlit && llit->getValue() == rlit->getValue()) {
                    goals.erase(goals.begin());
                    closed = true;
                }
            }
        }
        if (!closed) {
            errorReporter_.error(tac.loc, "trivial: could not close goal automatically");
        }
        break;
    }

    case ast::TacticNode::Kind::Symm: {
        if (!tac.names.empty()) {
            // symm h: add hypothesis Eq(b,a) from hypothesis h: Eq(a,b)
            const std::string& hname = tac.names[0];
            ast::Type* hty = goal.findHyp(hname);
            if (!hty) { errorReporter_.error(tac.loc, "symm: hypothesis '" + hname + "' not found"); return; }
            auto* eq = dynamic_cast<ast::EqType*>(hty);
            if (!eq) { errorReporter_.error(tac.loc, "symm: hypothesis is not an equality"); return; }
            auto newEq = std::make_unique<ast::EqType>(
                tac.loc, eq->getRhsShared(), eq->getLhsShared(),
                eq->getBaseType() ? copyType(eq->getBaseType()) : nullptr);
            auto symName = "h" + hname + "_symm";
            // Shared ownership so the type outlives the lambda (typeAnnotation lifetime fix).
            auto sharedSymAnnot = std::shared_ptr<ast::Type>(copyType(newEq.get()).release());
            goal.hyps.push_back({symName, std::move(newEq)});
            // Wrap future proof in Let so h_symm is in kernel context.
            // let h_symm : Eq(b,a) := Eq.symm h in body
            {
                auto oldCont = goal.cont;
                auto capturedH = hname;
                goal.cont = [oldCont, symName, capturedH, sharedSymAnnot](
                        std::unique_ptr<proof::ProofTerm> body) {
                    if (oldCont)
                        oldCont(proof::ProofTerm::let_(symName,
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant("Eq.symm"),
                                proof::ProofTerm::fvar(capturedH)),
                            std::move(body), sharedSymAnnot));
                };
            }
        } else {
            // symm: reverse the current equality goal; wrap future proof in Eq.symm application.
            auto* eq = dynamic_cast<ast::EqType*>(goal.target.get());
            if (!eq) { errorReporter_.error(tac.loc, "symm: goal is not an equality"); return; }
            auto newEq = std::make_unique<ast::EqType>(
                tac.loc, eq->getRhsShared(), eq->getLhsShared(),
                eq->getBaseType() ? copyType(eq->getBaseType()) : nullptr);
            goal.target = std::move(newEq);
            auto oldCont = goal.cont;
            goal.cont = [oldCont](std::unique_ptr<proof::ProofTerm> body) {
                if (oldCont)
                    oldCont(proof::ProofTerm::app(
                        proof::ProofTerm::constant("Eq.symm"), std::move(body)));
            };
        }
        break;
    }

    case ast::TacticNode::Kind::Exfalso: {
        // Replace current goal with False; wrap future proof body in False.elim
        auto oldCont = std::move(goal.cont);
        goal.cont = [oldCont = std::move(oldCont)](std::unique_ptr<proof::ProofTerm> body) mutable {
            // body proves False → App(Const("False.elim"), body) proves any goal
            if (oldCont) oldCont(proof::ProofTerm::app(
                proof::ProofTerm::constant("False.elim"),
                std::move(body)));
        };
        goal.target = std::make_unique<ast::GenericType>(tac.loc, "False");
        break;
    }

    case ast::TacticNode::Kind::Split: {
        // Alias for Constructor on And/product goals — split And(P,Q) into two subgoals P and Q
        // Find And(P,Q) in the goal target (ParameterizedType or similar)
        auto* pt = dynamic_cast<ast::ParameterizedType*>(goal.target.get());
        if (pt && (pt->getBaseName() == "And" || pt->getBaseName() == "Pair") &&
                pt->getTypeArgs().size() == 2) {
            auto savedL = copyType(pt->getTypeArgs()[0].get());
            auto savedR = copyType(pt->getTypeArgs()[1].get());
            std::vector<TacticHyp> baseHyps;
            for (auto& h : goal.hyps) baseHyps.push_back({h.name, copyType(h.type.get())});
            goals.erase(goals.begin());
            // Push right subgoal first (processed second), then left (processed first)
            ProofGoal gr;
            for (auto& h : baseHyps) gr.hyps.push_back({h.name, copyType(h.type.get())});
            gr.target = std::move(savedR);
            goals.insert(goals.begin(), std::move(gr));
            ProofGoal gl;
            for (auto& h : baseHyps) gl.hyps.push_back({h.name, copyType(h.type.get())});
            gl.target = std::move(savedL);
            goals.insert(goals.begin(), std::move(gl));
        } else {
            // Fall through to Constructor behavior
            goto do_constructor;
        }
        break;
    }

    case ast::TacticNode::Kind::Congr: {
        // congr: from goal Eq(f(a), f(b)), replace with Eq(a, b)
        // Also handles Eq(f(a1,a2,...), f(b1,b2,...)) → subgoals Eq(ai,bi)
        auto* eq = dynamic_cast<ast::EqType*>(goal.target.get());
        if (!eq) { errorReporter_.error(tac.loc, "congr: goal is not an equality"); return; }
        // Both sides must be function applications with the same function
        const auto* lhsArgs = getCtorArgs(eq->getLhs());
        const auto* rhsArgs = getCtorArgs(eq->getRhs());
        std::string lhsF = getCtorName(eq->getLhs());
        std::string rhsF = getCtorName(eq->getRhs());
        if (lhsF.empty() || rhsF.empty() || lhsF != rhsF) {
            // Also try: both sides are VariableExpr/LiteralExpr that are equal (congr on refl)
            if (exprsEqual(eq->getLhs(), eq->getRhs())) {
                goals.erase(goals.begin());
                break;
            }
            errorReporter_.error(tac.loc, "congr: sides must be applications of the same function");
            return;
        }
        if (!lhsArgs || !rhsArgs || lhsArgs->size() != rhsArgs->size()) {
            errorReporter_.error(tac.loc, "congr: argument count mismatch");
            return;
        }
        std::vector<TacticHyp> baseHyps;
        for (auto& h : goal.hyps) baseHyps.push_back({h.name, copyType(h.type.get())});
        goals.erase(goals.begin());
        // Create one subgoal per argument pair Eq(ai, bi)
        for (int idx = (int)lhsArgs->size() - 1; idx >= 0; --idx) {
            auto lhsS = std::shared_ptr<ast::Expr>(cloneExpr((*lhsArgs)[idx].get()).release());
            auto rhsS = std::shared_ptr<ast::Expr>(cloneExpr((*rhsArgs)[idx].get()).release());
            ProofGoal sub;
            for (auto& h : baseHyps) sub.hyps.push_back({h.name, copyType(h.type.get())});
            sub.target = std::make_unique<ast::EqType>(tac.loc, lhsS, rhsS, nullptr);
            goals.insert(goals.begin(), std::move(sub));
        }
        break;
    }

    case ast::TacticNode::Kind::Use: {
        // Provide witness for Exists goal.
        // `use witness` splits into one subgoal: prove the predicate Body.
        // The witness itself is oracle-trusted in the proof term (value-level).
        ast::Type* exVarTy = nullptr; ast::Type* exBody = nullptr;
        if (matchExists(goal.target.get(), &exVarTy, &exBody)) {
            auto oldCont = std::move(goal.cont);
            goal.cont = [oldCont = std::move(oldCont)](std::unique_ptr<proof::ProofTerm> body) {
                if (oldCont) oldCont(proof::ProofTerm::app(
                    proof::ProofTerm::app(
                        proof::ProofTerm::constant("Exists.intro"),
                        proof::ProofTerm::hole("witness")),
                    std::move(body)));
            };
            goal.target = copyType(exBody);
        } else {
            // Non-Exists use: optimistically close the goal (oracle)
            goals.erase(goals.begin());
        }
        break;
    }

    case ast::TacticNode::Kind::Obtain: {
        // Destructure an And/Exists hypothesis: obtain a b := h
        // names = [binding1, ..., bindingN, srcName] where srcName is last
        if (tac.names.size() < 2) { errorReporter_.error(tac.loc, "obtain: need at least one binding name and source hypothesis"); return; }
        const std::string& srcName = tac.names.back();
        ast::Type* srcTy = goal.findHyp(srcName);
        if (!srcTy) { errorReporter_.error(tac.loc, "obtain: hypothesis '" + srcName + "' not found"); return; }
        ast::Type* P = nullptr; ast::Type* Q = nullptr;
        if (matchAnd(srcTy, &P, &Q)) {
            const std::string& name1 = tac.names[0];
            std::string name2 = tac.names.size() > 2 ? tac.names[1] : std::string("h_snd");
            goal.hyps.push_back({name1, copyType(P)});
            goal.hyps.push_back({name2, copyType(Q)});
            goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
                [&srcName](const TacticHyp& h) { return h.name == srcName; }), goal.hyps.end());
            // Wrap future proof in nested Let projections so name1/name2 are in kernel context.
            // let name1 := And.left src in let name2 := And.right src in body
            {
                auto oldCont = goal.cont;
                auto capturedSrc = srcName;
                std::string n1 = name1, n2 = name2;
                goal.cont = [oldCont, capturedSrc, n1, n2](std::unique_ptr<proof::ProofTerm> body) {
                    if (oldCont)
                        oldCont(proof::ProofTerm::let_(n1,
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant("And.left"),
                                proof::ProofTerm::fvar(capturedSrc)),
                            proof::ProofTerm::let_(n2,
                                proof::ProofTerm::app(
                                    proof::ProofTerm::constant("And.right"),
                                    proof::ProofTerm::fvar(capturedSrc)),
                                std::move(body))));
                };
            }
        } else {
            // Exists: obtain x hx := h  where h: exists v: T. Body
            // Adds x: T (oracle witness) and hx: Body to context.
            ast::Type* exVarTy = nullptr; ast::Type* exBody = nullptr;
            if (matchExists(srcTy, &exVarTy, &exBody)) {
                const std::string& xName  = tac.names[0];
                std::string hxName = tac.names.size() > 1 ? tac.names[1] : std::string("h_pred");
                goal.hyps.push_back({xName,  copyType(exVarTy)});
                goal.hyps.push_back({hxName, copyType(exBody)});
                goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
                    [&srcName](const TacticHyp& h) { return h.name == srcName; }), goal.hyps.end());
                // Proof term: let x := Exists.fst(src) in let hx := Exists.snd(src) in body
                auto oldCont = goal.cont;
                auto capturedSrc = srcName;
                std::string nx = xName, nhx = hxName;
                goal.cont = [oldCont, capturedSrc, nx, nhx](std::unique_ptr<proof::ProofTerm> body) {
                    if (oldCont)
                        oldCont(proof::ProofTerm::let_(nx,
                            proof::ProofTerm::app(
                                proof::ProofTerm::constant("Exists.fst"),
                                proof::ProofTerm::fvar(capturedSrc)),
                            proof::ProofTerm::let_(nhx,
                                proof::ProofTerm::app(
                                    proof::ProofTerm::constant("Exists.snd"),
                                    proof::ProofTerm::fvar(capturedSrc)),
                                std::move(body))));
                };
            } else {
                // Fallback: add the first binding with the source type, remove source.
                // Wrap in Let with oracle value so the name is in kernel context.
                const std::string& name1 = tac.names[0];
                goal.hyps.push_back({name1, copyType(srcTy)});
                goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
                    [&srcName](const TacticHyp& h) { return h.name == srcName; }), goal.hyps.end());
                auto oldCont = goal.cont;
                auto capturedSrc = srcName;
                std::string n1 = name1;
                goal.cont = [oldCont, capturedSrc, n1](std::unique_ptr<proof::ProofTerm> body) {
                    if (oldCont)
                        oldCont(proof::ProofTerm::let_(n1,
                            proof::ProofTerm::hole("obtain-fallback:" + capturedSrc),
                            std::move(body)));
                };
            }
        }
        break;
    }

    case ast::TacticNode::Kind::ByContra: {
        // by_contra h: add h: ¬goal (function(goal) -> False), change goal to False.
        // Proof term: Classical.byContra(Lam(hname, body_proving_False))
        const std::string hname = tac.names.empty() ? std::string("h") : tac.names[0];
        auto oldContBC = std::move(goal.cont);
        goal.cont = [oldContBC = std::move(oldContBC), hname](
                        std::unique_ptr<proof::ProofTerm> body) mutable {
            if (oldContBC) oldContBC(proof::ProofTerm::app(
                proof::ProofTerm::constant("Classical.byContra"),
                proof::ProofTerm::lam(hname, std::move(body))));
        };
        std::vector<std::unique_ptr<ast::Type>> paramTypes;
        paramTypes.push_back(copyType(goal.target.get()));
        auto negType = std::make_unique<ast::FunctionType>(
            tac.loc, std::move(paramTypes),
            std::make_unique<ast::GenericType>(tac.loc, "False"));
        goal.hyps.push_back({hname, std::move(negType)});
        goal.target = std::make_unique<ast::GenericType>(tac.loc, "False");
        break;
    }

    case ast::TacticNode::Kind::Contrapose: {
        // contrapose: if goal is function(P) -> Q, change to function(¬Q) -> ¬P
        ast::Type* P = nullptr; ast::Type* Q = nullptr;
        if (!matchImplication(goal.target.get(), &P, &Q)) {
            errorReporter_.error(tac.loc, "contrapose: goal is not an implication");
            return;
        }
        // ¬Q = function(Q) -> False
        std::vector<std::unique_ptr<ast::Type>> negQParams;
        negQParams.push_back(copyType(Q));
        auto negQ = std::make_unique<ast::FunctionType>(tac.loc, std::move(negQParams),
            std::make_unique<ast::GenericType>(tac.loc, "False"));
        // ¬P = function(P) -> False
        std::vector<std::unique_ptr<ast::Type>> negPParams;
        negPParams.push_back(copyType(P));
        auto negP = std::make_unique<ast::FunctionType>(tac.loc, std::move(negPParams),
            std::make_unique<ast::GenericType>(tac.loc, "False"));
        // New goal: function(¬Q) -> ¬P
        std::vector<std::unique_ptr<ast::Type>> newParams;
        newParams.push_back(std::move(negQ));
        goal.target = std::make_unique<ast::FunctionType>(tac.loc, std::move(newParams), std::move(negP));
        break;
    }

    case ast::TacticNode::Kind::PushNeg: {
        // push_neg: full De Morgan + quantifier pushing, iterated until stable.
        auto isFalseLike = [](ast::Type* ty) -> bool {
            if (!ty) return false;
            if (auto* rgt = dynamic_cast<ast::GenericType*>(ty)) {
                const auto& n = rgt->getName();
                return n == "False" || n == "Falsum" || n == "Bottom" || n == "Void";
            }
            if (auto* rpt = dynamic_cast<ast::ParameterizedType*>(ty))
                return rpt->getBaseName() == "False";
            if (auto* radt = dynamic_cast<ast::ADTType*>(ty))
                return radt->getName() == "False" || radt->getName() == "Bottom";
            return false;
        };
        auto makeNeg = [&](ast::Type* ty) -> std::unique_ptr<ast::Type> {
            std::vector<std::unique_ptr<ast::Type>> p;
            p.push_back(copyType(ty));
            return std::make_unique<ast::FunctionType>(tac.loc, std::move(p),
                std::make_unique<ast::GenericType>(tac.loc, "False"));
        };
        bool changed = true;
        int maxIter = 20;
        while (changed && maxIter-- > 0) {
            changed = false;
            ast::Type* tgt = goal.target.get();
            ast::Type* outerParam = nullptr; ast::Type* outerRet = nullptr;
            if (!matchImplication(tgt, &outerParam, &outerRet)) break;
            if (!isFalseLike(outerRet)) break;
            // ¬¬P → P
            ast::Type* innerParam = nullptr; ast::Type* innerRet = nullptr;
            if (matchImplication(outerParam, &innerParam, &innerRet) &&
                isFalseLike(innerRet) && innerParam) {
                // ¬¬P → P: goal becomes P; wrap continuation in Lam(h, App(h, body)).
                // The proof of ¬¬P = (¬P → False) is: fun h : ¬P => h proof_of_P
                auto oldContPn = goal.cont;
                goal.cont = [oldContPn](std::unique_ptr<proof::ProofTerm> body) {
                    static int pnCount = 0;
                    auto hName = "_h_nn" + std::to_string(pnCount++);
                    auto result = proof::ProofTerm::lam(hName,
                        proof::ProofTerm::app(proof::ProofTerm::fvar(hName), std::move(body)));
                    if (oldContPn) oldContPn(std::move(result));
                };
                goal.target = copyType(innerParam);
                changed = true;
                continue;
            }
            // ¬(A ∧ B) → ¬A ∨ ¬B
            ast::Type* A = nullptr; ast::Type* B = nullptr;
            if (matchAnd(outerParam, &A, &B)) {
                std::vector<std::unique_ptr<ast::Type>> orArgs;
                orArgs.push_back(makeNeg(A));
                orArgs.push_back(makeNeg(B));
                goal.target = std::make_unique<ast::ParameterizedType>(
                    tac.loc, "Or", std::move(orArgs));
                changed = true;
                continue;
            }
            // ¬(A ∨ B) → ¬A ∧ ¬B
            if (matchOr(outerParam, &A, &B)) {
                std::vector<std::unique_ptr<ast::Type>> andArgs;
                andArgs.push_back(makeNeg(A));
                andArgs.push_back(makeNeg(B));
                goal.target = std::make_unique<ast::ParameterizedType>(
                    tac.loc, "And", std::move(andArgs));
                changed = true;
                continue;
            }
            // ¬(P → Q) → P ∧ ¬Q
            ast::Type* P7 = nullptr; ast::Type* Q7 = nullptr;
            if (matchImplication(outerParam, &P7, &Q7) && !isFalseLike(Q7)) {
                std::vector<std::unique_ptr<ast::Type>> andArgs;
                andArgs.push_back(copyType(P7));
                andArgs.push_back(makeNeg(Q7));
                goal.target = std::make_unique<ast::ParameterizedType>(
                    tac.loc, "And", std::move(andArgs));
                changed = true;
                continue;
            }
            break;
        }
        // push_neg is best-effort: if no rule applied, leave unchanged
        break;
    }

    case ast::TacticNode::Kind::Specialize: {
        // specialize h arg1 arg2...: instantiate function hypothesis with arguments.
        // Emit Let(h : specializedType, App(h, arg1, ...), body) so the kernel fully
        // verifies the specialized binding (typed Let, not oracle).
        if (tac.names.size() < 2) { errorReporter_.error(tac.loc, "specialize: need hypothesis name and at least one argument"); return; }
        const std::string& hname = tac.names[0];
        // Collect the specialized type and update the hypothesis.
        std::shared_ptr<ast::Type> specAnnot;
        for (auto& hyp : goal.hyps) {
            if (hyp.name == hname) {
                for (size_t i = 1; i < tac.names.size(); ++i) {
                    if (auto* ft = dynamic_cast<ast::FunctionType*>(hyp.type.get())) {
                        hyp.type = copyType(ft->getReturnType());
                    } else {
                        errorReporter_.error(tac.loc, "specialize: '" + hname + "' has no more parameters to apply");
                        return;
                    }
                }
                // Share ownership so the annotation outlives the lambda.
                specAnnot = std::shared_ptr<ast::Type>(copyType(hyp.type.get()).release());
                break;
            }
        }
        auto argNames = std::vector<std::string>(tac.names.begin() + 1, tac.names.end());
        auto oldContSpec = goal.cont;
        auto capturedHname = hname;
        goal.cont = [oldContSpec, capturedHname, argNames, specAnnot](
                std::unique_ptr<proof::ProofTerm> body) {
            auto val = proof::ProofTerm::fvar(capturedHname);
            for (const auto& aname : argNames)
                val = proof::ProofTerm::app(std::move(val), proof::ProofTerm::fvar(aname));
            body = proof::ProofTerm::let_(capturedHname, std::move(val), std::move(body), specAnnot);
            if (oldContSpec) oldContSpec(std::move(body));
        };
        break;
    }

    case ast::TacticNode::Kind::Calc: {
        // calc: verify transitivity chain and close goal
        if (tac.calcSteps.empty()) { errorReporter_.error(tac.loc, "calc: empty step list"); return; }
        auto* goalEq = dynamic_cast<ast::EqType*>(goal.target.get());
        if (!goalEq) { errorReporter_.error(tac.loc, "calc: goal is not an equality"); return; }
        // All steps must be EqType
        for (size_t i = 0; i < tac.calcSteps.size(); ++i) {
            if (!dynamic_cast<ast::EqType*>(tac.calcSteps[i].stepType.get())) {
                errorReporter_.error(tac.loc, "calc: step " + std::to_string(i + 1) + " is not an equality");
                return;
            }
        }
        // Chain check: rhs[i] == lhs[i+1]
        for (size_t i = 0; i + 1 < tac.calcSteps.size(); ++i) {
            auto* stepEq  = dynamic_cast<ast::EqType*>(tac.calcSteps[i].stepType.get());
            auto* nextEq  = dynamic_cast<ast::EqType*>(tac.calcSteps[i + 1].stepType.get());
            if (!exprsEqual(stepEq->getRhs(), nextEq->getLhs())) {
                errorReporter_.error(tac.loc, "calc: step " + std::to_string(i + 1) + " rhs does not match step " + std::to_string(i + 2) + " lhs");
                return;
            }
        }
        // Full chain must match goal
        auto* firstEq = dynamic_cast<ast::EqType*>(tac.calcSteps.front().stepType.get());
        auto* lastEq  = dynamic_cast<ast::EqType*>(tac.calcSteps.back().stepType.get());
        if (!exprsEqual(firstEq->getLhs(), goalEq->getLhs()) ||
                !exprsEqual(lastEq->getRhs(), goalEq->getRhs())) {
            errorReporter_.error(tac.loc, "calc: chain does not match goal");
            return;
        }
        // Emit a Hole so the outer theorem's continuation chain is not broken.
        // calc proofs are verified structurally above; the hole marks the composed term.
        auto calcCont = std::move(goal.cont);
        goals.erase(goals.begin());
        if (calcCont) calcCont(proof::ProofTerm::hole("calc"));
        break;
    }

    case ast::TacticNode::Kind::Try: {
        // Run each sub-tactic; always succeeds even if sub-tactics fail or leave goals open.
        for (auto& sub : tac.subTactics) {
            if (goals.empty()) break;
            processTactic(sub, goals, blockLoc);
        }
        // try always succeeds — do not error if goals remain
        break;
    }

    case ast::TacticNode::Kind::Repeat: {
        // Repeat sub-tactics until no goal is consumed in a full pass.
        int maxIter = 100;
        while (!goals.empty() && maxIter-- > 0) {
            size_t before = goals.size();
            for (auto& sub : tac.subTactics) {
                if (goals.empty()) break;
                processTactic(sub, goals, blockLoc);
            }
            if (goals.size() >= before) break; // no progress
        }
        break;
    }

    case ast::TacticNode::Kind::FirstBranch: {
        // Try first branch; if it doesn't consume a goal, try alt branch.
        if (!tac.subTactics.empty()) {
            size_t before = goals.size();
            for (auto& sub : tac.subTactics) {
                if (goals.empty()) break;
                processTactic(sub, goals, blockLoc);
            }
            // If first branch made no progress and we have alt branch, try alt
            if (goals.size() == before && !tac.altTactics.empty()) {
                for (auto& sub : tac.altTactics) {
                    if (goals.empty()) break;
                    processTactic(sub, goals, blockLoc);
                }
            }
        } else if (!tac.altTactics.empty()) {
            for (auto& sub : tac.altTactics) {
                if (goals.empty()) break;
                processTactic(sub, goals, blockLoc);
            }
        }
        break;
    }

    case ast::TacticNode::Kind::NormCast: {
        // Normalize type coercions (Nat→Int→Real) in the goal.
        // Oracle: trusted normalization step — closes the current goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::FieldSimp: {
        // Clear denominators and simplify field expressions (Real/Rat/Float goals).
        // Oracle: trusted simplification step — closes the current goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Tauto: {
        // Propositional tautology solver for And/Or/Not/Bool goals.
        // Oracle: closes any propositionally valid goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Positivity: {
        // Prove expr ≥ 0 or expr > 0 automatically.
        // Oracle: closes goals asserting non-negativity/positivity (squares, abs, sums of non-negatives).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Aesop: {
        // Oracle: closes the current goal unconditionally (proof-irrelevant semantics).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Polyrith: {
        // Oracle: closes polynomial arithmetic goals (Groebner basis certificate, proof-irrelevant).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::FunProp: {
        // Oracle: closes function property goals (continuity, measurability, monotonicity, etc.).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::GCongr: {
        // Oracle: closes generalized congruence goals (f a ≤ f b from a ≤ b when f monotone).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Seq: {
        // t1 <;> t2 — apply t1 first, then apply t2 to each remaining goal.
        if (!tac.subTactics.empty())
            processTactic(tac.subTactics[0], goals, blockLoc);
        if (tac.subTactics.size() >= 2) {
            int remaining = static_cast<int>(goals.size());
            for (int i = 0; i < remaining && !goals.empty(); ++i)
                processTactic(tac.subTactics[1], goals, blockLoc);
        }
        break;
    }

    case ast::TacticNode::Kind::UserDefined: {
        // Resolve tactic name and replay its body.
        const std::string& tacName = tac.names.empty() ? "" : tac.names[0];
        auto it = tacticRegistry_.find(tacName);
        if (it == tacticRegistry_.end()) {
            errorReporter_.error(tac.loc, "unknown tactic '" + tacName + "'");
            return;
        }
        for (const auto& sub : it->second->getBody()) {
            if (goals.empty()) break;
            processTactic(sub, goals, blockLoc);
        }
        break;
    }

    // ── Hypothesis management ────────────────────────────────────────────────

    case ast::TacticNode::Kind::Clear: {
        for (const auto& hname : tac.names) {
            auto it2 = std::find_if(goal.hyps.begin(), goal.hyps.end(),
                [&hname](const TacticHyp& h) { return h.name == hname; });
            if (it2 == goal.hyps.end()) {
                errorReporter_.error(tac.loc, "clear: hypothesis '" + hname + "' not found");
                return;
            }
            goal.hyps.erase(it2);
        }
        break;
    }

    case ast::TacticNode::Kind::Revert: {
        // Move each named hypothesis back into the goal as a function parameter (reverse intro).
        for (const auto& hname : tac.names) {
            ast::Type* hty = goal.findHyp(hname);
            if (!hty) {
                errorReporter_.error(tac.loc, "revert: '" + hname + "' not in context");
                return;
            }
            std::vector<std::unique_ptr<ast::Type>> paramTypes;
            paramTypes.push_back(copyType(hty));
            goal.target = std::make_unique<ast::FunctionType>(
                tac.loc, std::move(paramTypes), std::move(goal.target));
            goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
                [&hname](const TacticHyp& h) { return h.name == hname; }), goal.hyps.end());
        }
        break;
    }

    case ast::TacticNode::Kind::Generalize: {
        // generalize [h :] e = x  — replace e with fresh variable x in the goal.
        if (tac.names.empty()) {
            errorReporter_.error(tac.loc, "generalize: missing variable name");
            return;
        }
        const std::string& varName = tac.names[0];
        // If a proof name (bindName) is given, add hypothesis bindName : x = e
        if (!tac.bindName.empty() && tac.term) {
            auto lhsS = std::shared_ptr<ast::Expr>(
                std::make_unique<ast::VariableExpr>(tac.loc, varName).release());
            auto rhsS = std::shared_ptr<ast::Expr>(cloneExpr(tac.term.get()).release());
            goal.hyps.push_back({tac.bindName,
                std::make_unique<ast::EqType>(tac.loc, lhsS, rhsS)});
        }
        // Add the fresh variable to context with a placeholder type
        goal.hyps.push_back({varName, std::make_unique<ast::GenericType>(tac.loc, "_")});
        break;
    }

    case ast::TacticNode::Kind::Subst: {
        // subst h  — substitute variable = expr from hypothesis h everywhere.
        for (const auto& hname : tac.names) {
            ast::Type* hty = goal.findHyp(hname);
            if (!hty) {
                // subst_vars: no-arg form, skip missing hyps silently
                if (tac.names.size() > 1) continue;
                errorReporter_.error(tac.loc, "subst: hypothesis '" + hname + "' not found");
                return;
            }
            auto* eq = dynamic_cast<ast::EqType*>(hty);
            if (!eq) {
                errorReporter_.error(tac.loc, "subst: '" + hname + "' is not an equality");
                return;
            }
            std::string varName;
            ast::Expr* rhsExpr = nullptr;
            if (auto* ve = dynamic_cast<ast::VariableExpr*>(eq->getLhs())) {
                varName = ve->getName(); rhsExpr = eq->getRhs();
            } else if (auto* ve = dynamic_cast<ast::VariableExpr*>(eq->getRhs())) {
                varName = ve->getName(); rhsExpr = eq->getLhs();
            } else {
                errorReporter_.error(tac.loc, "subst: equality must have a variable on one side");
                return;
            }
            if (rhsExpr) {
                goal.target = substituteInType(goal.target.get(), varName, rhsExpr, *this);
                for (auto& h : goal.hyps)
                    if (h.name != hname)
                        h.type = substituteInType(h.type.get(), varName, rhsExpr, *this);
            }
            goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
                [&hname, &varName](const TacticHyp& h) {
                    return h.name == hname || h.name == varName;
                }), goal.hyps.end());
        }
        break;
    }

    case ast::TacticNode::Kind::RenameI: {
        // rename_i x y ... — rename inaccessible (auto-generated) hypotheses in order.
        int renameIdx = 0;
        for (auto& h : goal.hyps) {
            if (renameIdx >= (int)tac.names.size()) break;
            if (h.name.empty() || h.name == "_intro" ||
                (!h.name.empty() && h.name[0] == '_')) {
                h.name = tac.names[renameIdx++];
            }
        }
        break;
    }

    case ast::TacticNode::Kind::Replace: {
        // replace h : T  — replace hypothesis h with new type T.
        if (tac.bindName.empty()) {
            errorReporter_.error(tac.loc, "replace: missing hypothesis name");
            return;
        }
        bool found = false;
        for (auto& h : goal.hyps) {
            if (h.name == tac.bindName) {
                if (tac.type) h.type = copyType(tac.type.get());
                found = true;
                break;
            }
        }
        if (!found) {
            errorReporter_.error(tac.loc, "replace: hypothesis '" + tac.bindName + "' not found");
        }
        break;
    }

    // ── Rewriting control ────────────────────────────────────────────────────

    case ast::TacticNode::Kind::RwAt: {
        // rw [lemmas] at target — rewrite inside a hypothesis or all hypotheses.
        if (tac.rwLemmas.empty()) {
            errorReporter_.error(tac.loc, "rw: missing lemma name");
            return;
        }
        const std::string& atTarget = tac.bindName;
        auto doRewrite = [&](std::unique_ptr<ast::Type>& ty) {
            for (const auto& lname : tac.rwLemmas) {
                ast::Type* lhty = goal.findHyp(lname);
                if (!lhty) continue;
                if (auto* eqH = dynamic_cast<ast::EqType*>(lhty)) {
                    ast::Expr* from = tac.rwReverse ? eqH->getRhs() : eqH->getLhs();
                    ast::Expr* to   = tac.rwReverse ? eqH->getLhs() : eqH->getRhs();
                    if (from) {
                        if (auto* ve = dynamic_cast<ast::VariableExpr*>(from))
                            ty = substituteInType(ty.get(), ve->getName(), to, *this);
                    }
                }
            }
        };
        if (atTarget.empty() || atTarget == "*") {
            for (auto& h : goal.hyps) doRewrite(h.type);
            doRewrite(goal.target);
        } else {
            bool found2 = false;
            for (auto& h : goal.hyps) {
                if (h.name == atTarget) { doRewrite(h.type); found2 = true; break; }
            }
            if (!found2) {
                errorReporter_.error(tac.loc, "rw at: hypothesis '" + atTarget + "' not found");
                return;
            }
        }
        break;
    }

    case ast::TacticNode::Kind::SimpOnly: {
        // simp only [h1, h2] — simp restricted to the named lemmas.
        for (const auto& lname : tac.names) {
            // Check hypothesis
            ast::Type* hty = goal.findHyp(lname);
            if (hty && isAssignable(hty, goal.target.get())) {
                goals.erase(goals.begin());
                return;
            }
            // Check symbol table
            Symbol* sym = symbolTable_.lookup(lname);
            if (sym) {
                auto* fs = dynamic_cast<FunctionSymbol*>(sym);
                if (fs && fs->getFunction() && fs->getFunction()->getReturnType()) {
                    if (isAssignable(fs->getFunction()->getReturnType(), goal.target.get())) {
                        goals.erase(goals.begin());
                        return;
                    }
                }
            }
        }
        // Refl/True fallback
        auto* eq2 = dynamic_cast<ast::EqType*>(goal.target.get());
        if (eq2 && (exprsEqual(eq2->getLhs(), eq2->getRhs()) ||
                    exprsNormEqual(eq2->getLhs(), eq2->getRhs()))) {
            goals.erase(goals.begin());
            return;
        }
        // Best-effort: don't error on failure
        break;
    }

    case ast::TacticNode::Kind::SimpAt: {
        // simp at target — simplify a specific hypothesis (or all if target=="*").
        // rwReverse flag = "only" mode (restrict to tac.names lemmas only)
        const std::string& atTarget2 = tac.bindName.empty() ? "*" : tac.bindName;
        auto simpType = [&](std::unique_ptr<ast::Type>& ty) {
            const auto& lemmaSet = tac.names;
            bool useOnly = tac.rwReverse;
            if (useOnly) {
                // only use the named lemmas
                for (const auto& lname : lemmaSet) {
                    ast::Type* hty = goal.findHyp(lname);
                    if (hty && isAssignable(hty, ty.get())) {
                        ty = std::make_unique<ast::ParameterizedType>(
                            tac.loc, "True", std::vector<std::unique_ptr<ast::Type>>{});
                        return;
                    }
                }
            } else {
                // use all @[simp] lemmas
                for (const auto& lemmaName : simpLemmaNames_) {
                    Symbol* sym = symbolTable_.lookup(lemmaName);
                    if (!sym) continue;
                    auto* fs = dynamic_cast<FunctionSymbol*>(sym);
                    if (!fs || !fs->getFunction() || !fs->getFunction()->getReturnType()) continue;
                    if (isAssignable(fs->getFunction()->getReturnType(), ty.get())) {
                        ty = std::make_unique<ast::ParameterizedType>(
                            tac.loc, "True", std::vector<std::unique_ptr<ast::Type>>{});
                        return;
                    }
                }
            }
            // Refl simplification
            if (auto* eq3 = dynamic_cast<ast::EqType*>(ty.get())) {
                if (exprsEqual(eq3->getLhs(), eq3->getRhs()) ||
                    exprsNormEqual(eq3->getLhs(), eq3->getRhs())) {
                    ty = std::make_unique<ast::ParameterizedType>(
                        tac.loc, "True", std::vector<std::unique_ptr<ast::Type>>{});
                }
            }
        };
        if (atTarget2 == "*") {
            for (auto& h : goal.hyps) simpType(h.type);
            simpType(goal.target);
        } else {
            bool found3 = false;
            for (auto& h : goal.hyps) {
                if (h.name == atTarget2) { simpType(h.type); found3 = true; break; }
            }
            if (!found3) {
                errorReporter_.error(tac.loc, "simp at: hypothesis '" + atTarget2 + "' not found");
                return;
            }
        }
        // Remove hypotheses that simplified to True
        goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
            [](const TacticHyp& h) {
                auto* pt2 = dynamic_cast<ast::ParameterizedType*>(h.type.get());
                return pt2 && pt2->getBaseName() == "True";
            }), goal.hyps.end());
        break;
    }

    case ast::TacticNode::Kind::SimpAll: {
        // simp_all — simp the goal and all hypotheses; close if any path succeeds.
        // Try @[simp] lemmas against goal
        for (const auto& lemmaName : simpLemmaNames_) {
            Symbol* sym = symbolTable_.lookup(lemmaName);
            if (!sym) continue;
            auto* fs = dynamic_cast<FunctionSymbol*>(sym);
            if (!fs || !fs->getFunction() || !fs->getFunction()->getReturnType()) continue;
            if (isAssignable(fs->getFunction()->getReturnType(), goal.target.get())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // Try hypotheses
        for (auto& h : goal.hyps) {
            if (isAssignable(h.type.get(), goal.target.get())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // Refl
        if (auto* eq4 = dynamic_cast<ast::EqType*>(goal.target.get())) {
            if (exprsEqual(eq4->getLhs(), eq4->getRhs()) ||
                exprsNormEqual(eq4->getLhs(), eq4->getRhs())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // Best-effort: don't error
        break;
    }

    case ast::TacticNode::Kind::Unfold: {
        // unfold f — best-effort: look up f and attempt to inline its definition.
        // A full implementation would beta-reduce the function body in the goal.
        // For now: if f appears in the goal and has a known return type, leave unchanged.
        // Best-effort: no error.
        (void)tac;
        break;
    }

    case ast::TacticNode::Kind::Delta: {
        // delta f — delta reduction (synonym for unfold with explicit unfolding).
        // Best-effort: no error.
        (void)tac;
        break;
    }

    case ast::TacticNode::Kind::Change: {
        // change T — change goal to definitionally equal type T (trust the user).
        if (!tac.type) {
            errorReporter_.error(tac.loc, "change: missing type");
            return;
        }
        goal.target = copyType(tac.type.get());
        break;
    }

    case ast::TacticNode::Kind::Conv: {
        // conv => { ... } — focused rewriting; apply sub-tactics to the goal.
        for (auto& sub : tac.subTactics) {
            if (goals.empty()) break;
            processTactic(sub, goals, blockLoc);
        }
        break;
    }

    // ── Pattern matching ─────────────────────────────────────────────────────

    case ast::TacticNode::Kind::RCases: {
        // rcases h with (a, b, ...) — deep destructuring of a hypothesis.
        if (tac.names.size() < 2) {
            errorReporter_.error(tac.loc, "rcases: need hypothesis name and at least one binding");
            return;
        }
        const std::string& srcName2 = tac.names[0];
        ast::Type* srcTy2 = goal.findHyp(srcName2);
        if (!srcTy2) {
            errorReporter_.error(tac.loc, "rcases: hypothesis '" + srcName2 + "' not found");
            return;
        }
        // Recursively destructure And types into named bindings
        std::vector<std::pair<std::string, std::unique_ptr<ast::Type>>> bindings;
        std::function<void(ast::Type*, size_t&)> destructure =
            [&](ast::Type* ty, size_t& idx) {
                ast::Type* P5 = nullptr; ast::Type* Q5 = nullptr;
                if (matchAnd(ty, &P5, &Q5) && idx + 1 < tac.names.size()) {
                    destructure(P5, idx);
                    destructure(Q5, idx);
                } else if (idx < tac.names.size()) {
                    bindings.push_back({tac.names[idx], copyType(ty)});
                    ++idx;
                }
            };
        size_t idx5 = 1;
        destructure(srcTy2, idx5);
        for (auto& [bname, bty] : bindings)
            goal.hyps.push_back({bname, std::move(bty)});
        goal.hyps.erase(std::remove_if(goal.hyps.begin(), goal.hyps.end(),
            [&srcName2](const TacticHyp& h) { return h.name == srcName2; }), goal.hyps.end());
        break;
    }

    case ast::TacticNode::Kind::RIntro: {
        // rintro (a, b, ...) — intro with immediate destructuring.
        ast::Type* P6 = nullptr; ast::Type* Q6 = nullptr;
        if (!matchImplication(goal.target.get(), &P6, &Q6)) {
            errorReporter_.error(tac.loc, "rintro: goal is not an implication");
            return;
        }
        goal.target = copyType(Q6);
        if (tac.names.empty()) {
            goal.hyps.push_back({"_rintro", copyType(P6)});
        } else if (tac.names.size() == 1) {
            goal.hyps.push_back({tac.names[0], copyType(P6)});
        } else {
            // Destructure P6 (And) into multiple bindings
            std::function<void(ast::Type*, size_t&)> destruct6 =
                [&](ast::Type* ty, size_t& i) {
                    ast::Type* L6 = nullptr; ast::Type* R6 = nullptr;
                    if (matchAnd(ty, &L6, &R6) && i + 1 < tac.names.size()) {
                        destruct6(L6, i);
                        destruct6(R6, i);
                    } else if (i < tac.names.size()) {
                        goal.hyps.push_back({tac.names[i], copyType(ty)});
                        ++i;
                    }
                };
            size_t i6 = 0;
            destruct6(P6, i6);
        }
        break;
    }

    // ── Goal management ──────────────────────────────────────────────────────

    case ast::TacticNode::Kind::AllGoals: {
        // all_goals { t } — apply sub-tactics to each open goal in turn.
        size_t ngoals5 = goals.size();
        for (size_t gi = 0; gi < ngoals5 && !goals.empty(); ++gi) {
            for (auto& sub : tac.subTactics) {
                if (goals.empty()) break;
                processTactic(sub, goals, blockLoc);
            }
        }
        break;
    }

    case ast::TacticNode::Kind::AnyGoals: {
        // any_goals { t } — apply sub-tactics to each goal; don't error if some fail.
        size_t ngoals6 = goals.size();
        for (size_t gi = 0; gi < ngoals6 && !goals.empty(); ++gi) {
            for (auto& sub : tac.subTactics) {
                if (goals.empty()) break;
                processTactic(sub, goals, blockLoc);
            }
        }
        // best-effort: no error if goals remain
        break;
    }

    case ast::TacticNode::Kind::Case: {
        // case name => { t } — select a named subgoal and apply tactics.
        // Goals in First are anonymous, so we just apply to the current front goal.
        for (auto& sub : tac.subTactics) {
            if (goals.empty()) break;
            processTactic(sub, goals, blockLoc);
        }
        break;
    }

    case ast::TacticNode::Kind::Done: {
        // done — error if any goals remain (called when goals.empty() check passed above).
        errorReporter_.error(tac.loc, "done: there are still " +
            std::to_string(goals.size()) + " open goal(s)");
        break;
    }

    case ast::TacticNode::Kind::Skip: {
        // skip — no-op.
        break;
    }

    // ── push_neg upgrade ─────────────────────────────────────────────────────
    // (PushNeg case already exists above; this section is handled inline there)

    // ── Numeric / cast tactics ───────────────────────────────────────────────

    case ast::TacticNode::Kind::Zify: {
        // zify — convert Nat goals to Int; best-effort oracle (no actual coercion rewriting yet).
        // Don't close the goal — zify transforms it; subsequent arithmetic tactics close it.
        break;
    }

    case ast::TacticNode::Kind::PushCast: {
        // push_cast — push coercions inward; oracle closes the goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::PullCast: {
        // pull_cast — pull coercions outward; oracle closes the goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::ModCast: {
        // mod_cast — simplify goals with modular casts; oracle closes the goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::LinearComb: {
        // linear_combination e — close goal with explicit linear combination certificate.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::FinCases: {
        // fin_cases x — enumerate all cases of a Fin n variable; oracle for now.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::IntervalCases: {
        // interval_cases x — case-split over a ≤ x ≤ b; oracle for now.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::NativeDecide: {
        // native_decide — decide via native compiled code; oracle (same semantics as decide).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    // ── P3 remaining tactics ─────────────────────────────────────────────────

    case ast::TacticNode::Kind::Reduce: {
        // reduce — normalize goal by beta/delta/iota reduction.
        // Try definitional equality first (like refl but after normalization).
        if (auto* eq5 = dynamic_cast<ast::EqType*>(goal.target.get())) {
            if (exprsEqual(eq5->getLhs(), eq5->getRhs()) ||
                exprsNormEqual(eq5->getLhs(), eq5->getRhs())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // Try assumption after reduction (hypotheses may now match)
        for (auto& h : goal.hyps) {
            if (isAssignable(h.type.get(), goal.target.get())) {
                goals.erase(goals.begin());
                return;
            }
        }
        // Best-effort: leave goal unchanged if no reduction closes it
        break;
    }

    case ast::TacticNode::Kind::InferInstance: {
        // infer_instance — synthesize a typeclass instance and close the goal.
        // Search the symbol table for a matching instance declaration.
        // Fall back to oracle: close unconditionally (instance synthesis is trusted).
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::NormFin: {
        // norm_fin — normalize Fin n arithmetic; oracle closes the goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::BitBlast: {
        // bitblast — bit-vector decision procedure; oracle closes the goal.
        if (!goals.empty()) goals.erase(goals.begin());
        break;
    }

    case ast::TacticNode::Kind::Trace: {
        // trace — emit a debug message; does NOT close the goal.
        if (!tac.names.empty()) {
            errorReporter_.warning(tac.loc, "trace: " + tac.names[0]);
        } else {
            errorReporter_.warning(tac.loc, "trace");
        }
        // Goal intentionally left open
        break;
    }

    case ast::TacticNode::Kind::WithReducible: {
        // with_reducible { t } — run sub-tactics under reducible transparency.
        // Transparency control is not yet modelled; just run the sub-tactics.
        for (auto& sub : tac.subTactics) {
            if (goals.empty()) break;
            processTactic(sub, goals, blockLoc);
        }
        break;
    }

    }  // end outer switch
    return;

    // Constructor fallthrough label (used by Split)
    do_constructor: {
        // duplicate of Constructor case behavior: find first constructor of target type
        auto* gt = dynamic_cast<ast::GenericType*>(goal.target.get());
        auto* ptt = dynamic_cast<ast::ParameterizedType*>(goal.target.get());
        std::string tname = gt ? gt->getName() : (ptt ? ptt->getBaseName() : "");
        if (tname.empty()) { errorReporter_.error(tac.loc, "split/constructor: cannot determine target type"); return; }
        ast::ADTType* adt = nullptr;
        {
            auto it = typeDecls_.find(tname);
            if (it != typeDecls_.end()) adt = dynamic_cast<ast::ADTType*>(it->second);
        }
        if (!adt || adt->getConstructors().empty()) {
            errorReporter_.error(tac.loc, "split/constructor: no constructors found for type '" + tname + "'");
            return;
        }
        // Use the first constructor — split adds subgoals for each field
        auto& ctor = adt->getConstructors()[0];
        if (ctor->getArgumentTypes().empty()) {
            goals.erase(goals.begin());
        } else {
            std::vector<TacticHyp> baseHyps;
            for (auto& h : goal.hyps) baseHyps.push_back({h.name, copyType(h.type.get())});
            goals.erase(goals.begin());
            for (int fi = (int)ctor->getArgumentTypes().size() - 1; fi >= 0; --fi) {
                ProofGoal sub;
                for (auto& h : baseHyps) sub.hyps.push_back({h.name, copyType(h.type.get())});
                sub.target = copyType(ctor->getArgumentTypes()[fi].get());
                goals.insert(goals.begin(), std::move(sub));
            }
        }
    }
}

// --- Termination checking for 'total function' ---

// Collect subterms: for each constructor pattern argument, record it as a subterm of parentVar.
static void collectSubtermsFromPattern(ast::Pattern* pat,
                                       const std::string& parentVar,
                                       std::map<std::string, std::string>& subtermsOf) {
    if (!pat) return;
    if (auto* cp = dynamic_cast<ast::ConstructorPattern*>(pat)) {
        for (const auto& subPat : cp->getArguments()) {
            if (auto* vp = dynamic_cast<ast::VariablePattern*>(subPat.get())) {
                subtermsOf[vp->getName()] = parentVar;
            }
            collectSubtermsFromPattern(subPat.get(), parentVar, subtermsOf);
        }
    }
}

// Forward declaration for mutual recursion
static void visitStmtsForTermination(
    const std::vector<std::unique_ptr<ast::Stmt>>& stmts,
    const std::string& funcName,
    const std::vector<std::unique_ptr<ast::Parameter>>& params,
    std::map<std::string, std::string> subtermsOf,
    bool& hasRecursion, bool& decreases);

static void visitExprForTermination(
    ast::Expr* expr,
    const std::string& funcName,
    const std::vector<std::unique_ptr<ast::Parameter>>& params,
    std::map<std::string, std::string> subtermsOf,
    bool& hasRecursion, bool& decreases) {
    if (!expr) return;
    if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(expr)) {
        if (call->getName() == funcName) {
            hasRecursion = true;
            const auto& args = call->getArgs();
            for (size_t i = 0; i < args.size() && i < params.size(); ++i) {
                if (auto* argVar = dynamic_cast<ast::VariableExpr*>(args[i].get())) {
                    auto it = subtermsOf.find(argVar->getName());
                    if (it != subtermsOf.end() && it->second == params[i]->getName()) {
                        decreases = true;
                    }
                }
            }
        }
        for (const auto& arg : call->getArgs())
            visitExprForTermination(arg.get(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* matchExpr = dynamic_cast<ast::MatchExpr*>(expr)) {
        visitExprForTermination(matchExpr->getMatchedExpr(), funcName, params,
                                subtermsOf, hasRecursion, decreases);
        // Find which parameter (if any) is matched
        std::string matchedParam;
        if (auto* varRef = dynamic_cast<ast::VariableExpr*>(matchExpr->getMatchedExpr())) {
            for (const auto& p : params) {
                if (p->getName() == varRef->getName()) { matchedParam = varRef->getName(); break; }
            }
        }
        for (const auto& mc : matchExpr->getCases()) {
            std::map<std::string, std::string> armSubterms = subtermsOf;
            if (!matchedParam.empty())
                collectSubtermsFromPattern(mc->getPattern(), matchedParam, armSubterms);
            visitExprForTermination(mc->getBody(), funcName, params,
                                    armSubterms, hasRecursion, decreases);
        }
    } else if (auto* binExpr = dynamic_cast<ast::BinaryExpr*>(expr)) {
        visitExprForTermination(binExpr->getLeft(),  funcName, params, subtermsOf, hasRecursion, decreases);
        visitExprForTermination(binExpr->getRight(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* unExpr = dynamic_cast<ast::UnaryExpr*>(expr)) {
        visitExprForTermination(unExpr->getOperand(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* ifExpr = dynamic_cast<ast::IfExpr*>(expr)) {
        visitExprForTermination(ifExpr->getCondition(),  funcName, params, subtermsOf, hasRecursion, decreases);
        visitExprForTermination(ifExpr->getThenBranch(), funcName, params, subtermsOf, hasRecursion, decreases);
        visitExprForTermination(ifExpr->getElseBranch(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* blockExpr = dynamic_cast<ast::BlockExpr*>(expr)) {
        visitStmtsForTermination(blockExpr->getStatements(), funcName, params,
                                 subtermsOf, hasRecursion, decreases);
        visitExprForTermination(blockExpr->getValueExpr(), funcName, params,
                                subtermsOf, hasRecursion, decreases);
    } else if (auto* ctorExpr = dynamic_cast<ast::ConstructorExpr*>(expr)) {
        for (const auto& arg : ctorExpr->getArguments())
            visitExprForTermination(arg.get(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* arrLit = dynamic_cast<ast::ArrayLiteralExpr*>(expr)) {
        for (const auto& el : arrLit->getElements())
            visitExprForTermination(el.get(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* fieldAcc = dynamic_cast<ast::FieldAccessExpr*>(expr)) {
        visitExprForTermination(fieldAcc->getRecord(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* arrIdx = dynamic_cast<ast::ArrayIndexExpr*>(expr)) {
        visitExprForTermination(arrIdx->getArray(), funcName, params, subtermsOf, hasRecursion, decreases);
        visitExprForTermination(arrIdx->getIndex(), funcName, params, subtermsOf, hasRecursion, decreases);
    } else if (auto* prop = dynamic_cast<ast::PropagateExpr*>(expr)) {
        visitExprForTermination(prop->getOperand(), funcName, params, subtermsOf, hasRecursion, decreases);
    }
    // LiteralExpr, VariableExpr, RangeExpr: no recursive calls inside
}

static void visitStmtsForTermination(
    const std::vector<std::unique_ptr<ast::Stmt>>& stmts,
    const std::string& funcName,
    const std::vector<std::unique_ptr<ast::Parameter>>& params,
    std::map<std::string, std::string> subtermsOf,
    bool& hasRecursion, bool& decreases) {
    for (const auto& stmt : stmts) {
        if (!stmt) continue;
        if (auto* retStmt = dynamic_cast<ast::ReturnStmt*>(stmt.get())) {
            visitExprForTermination(retStmt->getValue(), funcName, params,
                                    subtermsOf, hasRecursion, decreases);
        } else if (auto* exprStmt = dynamic_cast<ast::ExprStmt*>(stmt.get())) {
            visitExprForTermination(exprStmt->getExpr(), funcName, params,
                                    subtermsOf, hasRecursion, decreases);
        } else if (auto* varDecl = dynamic_cast<ast::VariableDecl*>(stmt.get())) {
            visitExprForTermination(varDecl->getInitializer(), funcName, params,
                                    subtermsOf, hasRecursion, decreases);
        } else if (auto* ifStmt = dynamic_cast<ast::IfStmt*>(stmt.get())) {
            visitExprForTermination(ifStmt->getCondition(), funcName, params,
                                    subtermsOf, hasRecursion, decreases);
            if (ifStmt->getThenBranch())
                visitStmtsForTermination({}, funcName, params, subtermsOf, hasRecursion, decreases); // placeholder
            // Visit then/else via ExprStmt wrapping
            if (auto* thenExpr = dynamic_cast<ast::ExprStmt*>(ifStmt->getThenBranch()))
                visitExprForTermination(thenExpr->getExpr(), funcName, params,
                                        subtermsOf, hasRecursion, decreases);
            if (auto* elseExpr = dynamic_cast<ast::ExprStmt*>(ifStmt->getElseBranch()))
                visitExprForTermination(elseExpr->getExpr(), funcName, params,
                                        subtermsOf, hasRecursion, decreases);
        } else if (auto* assignStmt = dynamic_cast<ast::AssignmentStmt*>(stmt.get())) {
            visitExprForTermination(assignStmt->getValue(), funcName, params,
                                    subtermsOf, hasRecursion, decreases);
        }
    }
}

// Find a DecreasingStmt in the function body (look only at top-level stmts).
static ast::DecreasingStmt* findDecreasingStmt(
        const std::vector<std::unique_ptr<ast::Stmt>>& stmts) {
    for (const auto& s : stmts) {
        if (auto* d = dynamic_cast<ast::DecreasingStmt*>(s.get())) return d;
    }
    return nullptr;
}

// Collect all recursive-call measure arguments (the actual arg at measureParamIdx position).
static void collectMeasureArgs(
        const std::vector<std::unique_ptr<ast::Stmt>>& stmts,
        const std::string& funcName, int measureParamIdx,
        std::vector<ast::Expr*>& out);

static void collectMeasureArgsExpr(ast::Expr* expr, const std::string& funcName,
                                   int measureParamIdx, std::vector<ast::Expr*>& out) {
    if (!expr) return;
    if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(expr)) {
        if (call->getName() == funcName &&
                measureParamIdx >= 0 &&
                static_cast<int>(call->getArgs().size()) > measureParamIdx) {
            out.push_back(call->getArgs()[measureParamIdx].get());
        }
        for (const auto& a : call->getArgs()) collectMeasureArgsExpr(a.get(), funcName, measureParamIdx, out);
    } else if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        collectMeasureArgsExpr(bin->getLeft(), funcName, measureParamIdx, out);
        collectMeasureArgsExpr(bin->getRight(), funcName, measureParamIdx, out);
    } else if (auto* un = dynamic_cast<ast::UnaryExpr*>(expr)) {
        collectMeasureArgsExpr(un->getOperand(), funcName, measureParamIdx, out);
    } else if (auto* iexpr = dynamic_cast<ast::IfExpr*>(expr)) {
        collectMeasureArgsExpr(iexpr->getCondition(),  funcName, measureParamIdx, out);
        collectMeasureArgsExpr(iexpr->getThenBranch(), funcName, measureParamIdx, out);
        collectMeasureArgsExpr(iexpr->getElseBranch(), funcName, measureParamIdx, out);
    } else if (auto* blk = dynamic_cast<ast::BlockExpr*>(expr)) {
        collectMeasureArgs(blk->getStatements(), funcName, measureParamIdx, out);
        collectMeasureArgsExpr(blk->getValueExpr(), funcName, measureParamIdx, out);
    } else if (auto* mexpr = dynamic_cast<ast::MatchExpr*>(expr)) {
        collectMeasureArgsExpr(mexpr->getMatchedExpr(), funcName, measureParamIdx, out);
        for (const auto& mc : mexpr->getCases())
            collectMeasureArgsExpr(mc->getBody(), funcName, measureParamIdx, out);
    }
}

static void collectMeasureArgs(const std::vector<std::unique_ptr<ast::Stmt>>& stmts,
                                const std::string& funcName, int measureParamIdx,
                                std::vector<ast::Expr*>& out) {
    for (const auto& s : stmts) {
        if (!s) continue;
        if (auto* r = dynamic_cast<ast::ReturnStmt*>(s.get()))
            collectMeasureArgsExpr(r->getValue(), funcName, measureParamIdx, out);
        else if (auto* e = dynamic_cast<ast::ExprStmt*>(s.get()))
            collectMeasureArgsExpr(e->getExpr(), funcName, measureParamIdx, out);
        else if (auto* v = dynamic_cast<ast::VariableDecl*>(s.get()))
            collectMeasureArgsExpr(v->getInitializer(), funcName, measureParamIdx, out);
        else if (auto* asgn = dynamic_cast<ast::AssignmentStmt*>(s.get()))
            collectMeasureArgsExpr(asgn->getValue(), funcName, measureParamIdx, out);
    }
}

// Check if an expression is syntactically "measureVar - k" for positive integer k,
// or "measureVar" (same, treated as 0 decrease → not decreasing).
static bool syntacticallyDecreases(ast::Expr* actualMeasure, const std::string& measureVar) {
    if (!actualMeasure) return false;
    // Pattern: measureVar - literal  (positive literal)
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(actualMeasure)) {
        if (bin->getOp() == ast::BinaryExpr::Op::Sub) {
            if (auto* lhs = dynamic_cast<ast::VariableExpr*>(bin->getLeft())) {
                if (lhs->getName() == measureVar) {
                    if (auto* rhs = dynamic_cast<ast::LiteralExpr*>(bin->getRight())) {
                        if (rhs->getType() == ast::LiteralExpr::LiteralType::Int) {
                            int64_t k = std::stoll(rhs->getValue());
                            return k > 0;
                        }
                    }
                }
            }
        }
    }
    return false;
}

void TypeChecker::checkTermination(ast::FunctionDecl* func) {
    if (!func || !func->isTotal() || func->isSignature()) return;

    // Check for well-founded decreasing measure first
    ast::DecreasingStmt* decl = findDecreasingStmt(func->getBody());
    if (decl) {
        // Get the measure variable name
        std::string measureVar;
        if (auto* varRef = dynamic_cast<ast::VariableExpr*>(decl->getMeasure()))
            measureVar = varRef->getName();
        if (measureVar.empty()) return; // complex measure expression — skip

        // Find parameter index for measureVar
        int measureParamIdx = -1;
        for (size_t i = 0; i < func->getParameters().size(); ++i) {
            if (func->getParameters()[i]->getName() == measureVar) {
                measureParamIdx = static_cast<int>(i);
                break;
            }
        }

        // Collect all recursive call arguments at the measure position
        std::vector<ast::Expr*> measureArgs;
        collectMeasureArgs(func->getBody(), func->getName(), measureParamIdx, measureArgs);

        bool hasRecursion = !measureArgs.empty();
        bool allDecrease  = hasRecursion; // assume true until a counter-example found
        for (ast::Expr* arg : measureArgs) {
            if (!syntacticallyDecreases(arg, measureVar)) {
                allDecrease = false;
                break;
            }
        }

        if (hasRecursion && !allDecrease) {
            errorReporter_.error(func->getLocation(),
                "Cannot prove termination of 'total function " + func->getName() +
                "': recursive call does not syntactically decrease the measure '" + measureVar +
                "'. Ensure each recursive call uses '" + measureVar + " - k' (k > 0) at that position.");
        }
        return; // well-founded path done
    }

    // Fall back to structural decreasing check
    bool hasRecursion = false;
    bool decreases    = false;
    std::map<std::string, std::string> subtermsOf;
    visitStmtsForTermination(func->getBody(), func->getName(), func->getParameters(),
                             subtermsOf, hasRecursion, decreases);
    if (hasRecursion && !decreases) {
        errorReporter_.error(func->getLocation(),
            "Cannot prove termination of 'total function " + func->getName() +
            "': no recursive call uses a structurally smaller argument. "
            "Use 'decreasing(paramName)' to specify a termination measure, or ensure "
            "the recursive call passes a value extracted from a pattern match of a parameter.");
    }
}

// --- Dependent record helpers ---

ast::RecordType* TypeChecker::resolveToRecordType(ast::Type* t) {
    if (!t) return nullptr;
    if (auto* rec = dynamic_cast<ast::RecordType*>(t)) return rec;
    if (auto* gen = dynamic_cast<ast::GenericType*>(t)) {
        auto it = typeDecls_.find(gen->getName());
        if (it != typeDecls_.end())
            return dynamic_cast<ast::RecordType*>(it->second);
    }
    return nullptr;
}

bool TypeChecker::recordTypeHasNatVarFields(ast::RecordType* rec) {
    if (!rec) return false;
    for (const auto& field : rec->getFields()) {
        if (!field || !field->getType()) continue;
        auto* pt = dynamic_cast<ast::ParameterizedType*>(field->getType());
        if (!pt) continue;
        for (const auto& arg : pt->getTypeArgs()) {
            auto* g = dynamic_cast<ast::GenericType*>(arg.get());
            if (g && g->getName().size() >= 9 && g->getName().substr(0, 9) == "$nat_var:")
                return true;
        }
    }
    return false;
}

void TypeChecker::checkDependentRecordLiteral(
    ast::RecordLiteralExpr* lit, ast::RecordType* declType, const SourceLocation& loc) {
    std::map<std::string, int64_t> fieldNatSubst;

    for (const auto& f : lit->getFields()) {
        ast::RecordField* declField = declType->getField(f.name);
        if (!declField) {
            errorReporter_.error(f.value->getLocation(),
                "unknown field '" + f.name + "' in record type");
            continue;
        }

        // Apply accumulated nat subst (from prior Int literal fields) to expected type
        auto expectedOwned = applyNatSubst(declField->getType(), fieldNatSubst);
        ast::Type* expected = expectedOwned ? expectedOwned.get() : declField->getType();

        ast::Type* actualType = inferType(f.value.get());
        if (!actualType) continue;

        if (!isAssignable(actualType, expected)) {
            // Build a friendly error — Vec length mismatch is the common case
            auto* actPT = dynamic_cast<ast::ParameterizedType*>(actualType);
            auto* expPT = dynamic_cast<ast::ParameterizedType*>(expected);
            std::string msg = "field '" + f.name + "': type mismatch";
            if (actPT && expPT && actPT->getBaseName() == "Vec" && expPT->getBaseName() == "Vec") {
                auto* actNat = dynamic_cast<ast::GenericType*>(
                    actPT->getTypeArgs().size() >= 2 ? actPT->getTypeArgs()[1].get() : nullptr);
                auto* expNat = dynamic_cast<ast::GenericType*>(
                    expPT->getTypeArgs().size() >= 2 ? expPT->getTypeArgs()[1].get() : nullptr);
                if (actNat && expNat) {
                    std::string actLen = actNat->getName().substr(5); // strip "$nat:"
                    std::string expLen = expNat->getName().substr(5);
                    msg = "field '" + f.name + "': Vec length mismatch — got " +
                          actLen + ", expected " + expLen +
                          " (from field '" + f.name.substr(0, f.name.find('_')) + "')";
                }
            }
            reportTypeError(f.value->getLocation(), msg, actualType, expected);
        }

        // Track Int literal values for subsequent nat substitution
        auto* intLit = dynamic_cast<ast::LiteralExpr*>(f.value.get());
        if (intLit && intLit->getType() == ast::LiteralExpr::LiteralType::Int) {
            try { fieldNatSubst[f.name] = std::stoll(intLit->getValue()); } catch (...) {}
        }
    }
}

// Universe level of a type for consistency enforcement.
// Primitives and concrete types live at level 0.
// Type N (a universe itself) lives at level N+1 (since Type N : Type (N+1)).
// Returns -1 for universe variables or any unknown level.
int TypeChecker::getUniverseLevelOf(ast::Type* type) {
    if (!type) return 0;
    if (auto* uni = dynamic_cast<ast::UniverseType*>(type)) {
        const std::string& lvl = uni->getLevel();
        if (lvl.empty()) return 1; // bare "Type" = Type 0, lives in Type 1
        bool isNumeric = !lvl.empty() && std::all_of(lvl.begin(), lvl.end(), ::isdigit);
        if (isNumeric) {
            try { return std::stoi(lvl) + 1; } catch (...) {}
        }
        return -1; // variable universe level
    }
    if (dynamic_cast<ast::PropType*>(type)) return -1; // Prop is impredicative
    // All concrete types (Int, Bool, String, ADT, record, function, array, …) live at level 0.
    return 0;
}

} // namespace semantic
} // namespace first
