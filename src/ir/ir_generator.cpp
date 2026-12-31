#include "first/ir/ir_generator.h"
#include "first/ast/expressions.h"
#include "first/ast/statements.h"
#include "first/ast/types.h"
#include "first/ast/declarations.h"
#include "first/ast/match_case.h"
#include "first/ast/patterns.h"
#include "first/semantic/module_resolver.h"
#include "first/source_location.h"
#include <set>
#include <map>
#include <algorithm>
#include <functional>
#include <sstream>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/BasicBlock.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/DataLayout.h>
#include <llvm/Support/Alignment.h>
#include <llvm/Support/raw_ostream.h>
#include <llvm/Config/llvm-config.h>
#include <iostream>

namespace first {
namespace ir {

// hasTerminator() was removed in some LLVM builds; getTerminator() returns nullptr for empty blocks.
static inline bool bbHasTerminator(llvm::BasicBlock* bb) {
    return !bb->empty() && bb->back().isTerminator();
}

// Keep this in sync with FIRST_ARRAY_MAGIC in runtime/stdlib.cpp
static constexpr int64_t kFirstArrayMagic = 0x4652535441525259LL; // "FRSTARRY"

// Ensure no null type is ever passed to StructType::get (avoids backend crashes in ConstantHoisting/getTypeAtIndex).
static llvm::StructType* createStructTypeSafe(llvm::LLVMContext& ctx, std::vector<llvm::Type*> types) {
    llvm::Type* fallback = llvm::Type::getInt8Ty(ctx);
    for (auto& t : types) {
        if (!t || t->isVoidTy()) t = fallback;  // void is not a valid struct member
    }
    return llvm::StructType::get(ctx, types);
}

// Forward declaration for mutually recursive helpers.
static ast::VariableDecl* findVariableDeclInStatements(const std::vector<std::unique_ptr<ast::Stmt>>& stmts, const std::string& name);

// Find a VariableDecl by name in a single statement (recursively into blocks/if/for).
static ast::VariableDecl* findVariableDeclInStmt(ast::Stmt* stmt, const std::string& name) {
    if (!stmt) return nullptr;
    if (auto* vd = dynamic_cast<ast::VariableDecl*>(stmt)) {
        if (vd->getName() == name) return vd;
        return nullptr;
    }
    if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt)) {
        if (es->getExpr()) {
            if (auto* block = dynamic_cast<ast::BlockExpr*>(es->getExpr()))
                return findVariableDeclInStatements(block->getStatements(), name);
        }
        return nullptr;
    }
    if (auto* ifs = dynamic_cast<ast::IfStmt*>(stmt)) {
        if (ast::VariableDecl* found = findVariableDeclInStmt(ifs->getThenBranch(), name)) return found;
        if (ast::VariableDecl* found = findVariableDeclInStmt(ifs->getElseBranch(), name)) return found;
        return nullptr;
    }
    if (auto* forStmt = dynamic_cast<ast::ForInStmt*>(stmt))
        return findVariableDeclInStatements(forStmt->getBody(), name);
    return nullptr;
}

// Find a VariableDecl by name in a list of statements (recursively).
static ast::VariableDecl* findVariableDeclInStatements(const std::vector<std::unique_ptr<ast::Stmt>>& stmts, const std::string& name) {
    for (const auto& stmt : stmts) {
        if (ast::VariableDecl* found = findVariableDeclInStmt(stmt.get(), name)) return found;
    }
    return nullptr;
}

IRGenerator::IRGenerator(ErrorReporter& errorReporter, const std::string& moduleName)
    : errorReporter_(errorReporter)
    , ownedContext_(std::make_unique<llvm::LLVMContext>())
    , context_(*ownedContext_)
    , module_(std::make_unique<llvm::Module>(moduleName, context_))
    , builder_(std::make_unique<llvm::IRBuilder<>>(context_))
    , moduleResolver_(nullptr)
    , currentFunction_(nullptr)
    , currentValue_(nullptr)
    , currentProgram_(nullptr)
{
}

IRGenerator::IRGenerator(ErrorReporter& errorReporter, llvm::LLVMContext& externalContext,
                         const std::string& moduleName)
    : errorReporter_(errorReporter)
    , ownedContext_(nullptr)
    , context_(externalContext)
    , module_(std::make_unique<llvm::Module>(moduleName, context_))
    , builder_(std::make_unique<llvm::IRBuilder<>>(context_))
    , moduleResolver_(nullptr)
    , currentFunction_(nullptr)
    , currentValue_(nullptr)
    , currentProgram_(nullptr)
{
}

IRGenerator::~IRGenerator() = default;

bool IRGenerator::generate(ast::Program* program) {
    if (!program) {
        errorReporter_.error(
            SourceLocation(1, 1, "unknown"),
            "Cannot generate IR: AST is null"
        );
        return false;
    }
    
    // Visit the program node to generate IR
    program->accept(*this);
    
    return !errorReporter_.hasErrors();
}

void IRGenerator::printIR() const {
    if (module_) {
        module_->print(llvm::errs(), nullptr);
    }
}

bool IRGenerator::writeIRToFile(const std::string& filename) const {
    if (!module_) {
        return false;
    }
    
    std::error_code ec;
    llvm::raw_fd_ostream outFile(filename, ec);
    if (ec) {
        errorReporter_.error(
            SourceLocation(1, 1, filename),
            "Cannot open file for writing: " + filename + " - " + ec.message()
        );
        return false;
    }
    
    module_->print(outFile, nullptr);
    outFile.close();
    
    return true;
}

void IRGenerator::visitProgram(ast::Program* node) {
    if (!node) {
        return;
    }
    currentProgram_ = node;
    constructorIndexMap_.clear();
    nextConstructorTag_ = 0;
    typeDeclsMap_.clear();
    typeDeclParamsMap_.clear();
    recordMetadata_.clear();
    for (const auto& typeDecl : node->getTypeDecls()) {
        if (typeDecl && typeDecl->getType()) {
            typeDeclsMap_[typeDecl->getTypeName()] = typeDecl->getType();
            if (typeDecl->isGeneric())
                typeDeclParamsMap_[typeDecl->getTypeName()] = typeDecl->getTypeParams();
        }
    }
    // Merge type decls from loaded modules (e.g. Prelude's Option) so pattern match and convertType work
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& typeDecl : mod->getTypeDecls()) {
                if (!typeDecl || !typeDecl->getType()) continue;
                const std::string& name = typeDecl->getTypeName();
                if (typeDeclsMap_.find(name) != typeDeclsMap_.end()) continue;
                typeDeclsMap_[name] = typeDecl->getType();
                if (typeDecl->isGeneric())
                    typeDeclParamsMap_[name] = typeDecl->getTypeParams();
            }
        }
    }
    buildConstructorIndexMap(node);
    // Register ADT constructors from loaded modules' type decls (e.g. Option -> Some, None) so match works
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& typeDecl : mod->getTypeDecls()) {
                if (!typeDecl || !typeDecl->getType()) continue;
                registerADTFromType(typeDecl->getType());
            }
        }
    }

    // Set module name for this IR generation
    std::string moduleName = node->getModuleName();
    if (moduleName.empty()) {
        moduleName = "main";
    }

    // Update module name if different
    if (module_->getName() != moduleName) {
        module_->setModuleIdentifier(llvm::StringRef(moduleName));
    }

    // IMPORTANT: process imports first so we have external declarations available
    // when generating function bodies (so calls like `square(5)` resolve).
    for (const auto& import : node->getImports()) {
        import->accept(*this);
    }

    // Re-merge type decls: imports may have loaded new modules not yet in typeDeclsMap_
    // (e.g. Nat is defined in a module loaded transitively during import processing)
    if (moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* mod = moduleResolver_->getModule(modName);
            if (!mod) continue;
            for (const auto& typeDecl : mod->getTypeDecls()) {
                if (!typeDecl || !typeDecl->getType()) continue;
                const std::string& name = typeDecl->getTypeName();
                if (typeDeclsMap_.find(name) != typeDeclsMap_.end()) continue;
                typeDeclsMap_[name] = typeDecl->getType();
                if (typeDecl->isGeneric())
                    typeDeclParamsMap_[name] = typeDecl->getTypeParams();
            }
        }
    }

    // Generate named functions for implementation block members FIRST so call sites
    // use the correct return type (e.g. ptr for String) rather than the i64 default.
    for (const auto& impl : node->getImplementations()) {
        if (impl) impl->accept(*this);
    }

    // Generate IR for instance methods FIRST (before regular functions) so that
    // type class dispatch calls (e.g. show(n) -> __inst_Show_Int_show) find the
    // correct return type already declared.  Without this, a forward declaration
    // with the default i64 return type is emitted, then eraseFromParent() removes
    // it while it still has uses — a use-after-free that crashes LLVM 15 on Linux.
    for (const auto& inst : node->getInstances()) {
        if (!inst) continue;
        std::string typeKey;
        if (!inst->getTypeArgs().empty() && inst->getTypeArgs()[0]) {
            // Simple type name extraction
            ast::Type* t = inst->getTypeArgs()[0].get();
            if (auto* pt = dynamic_cast<ast::PrimitiveType*>(t)) {
                switch (pt->getKind()) {
                    case ast::PrimitiveType::Kind::Int:    typeKey = "Int"; break;
                    case ast::PrimitiveType::Kind::Float:  typeKey = "Float"; break;
                    case ast::PrimitiveType::Kind::Bool:   typeKey = "Bool"; break;
                    case ast::PrimitiveType::Kind::String: typeKey = "String"; break;
                    case ast::PrimitiveType::Kind::Char:   typeKey = "Char"; break;
                    default: typeKey = "Unit"; break;
                }
            } else if (auto* gt = dynamic_cast<ast::GenericType*>(t)) {
                typeKey = gt->getName();
            } else if (auto* pt2 = dynamic_cast<ast::ParameterizedType*>(t)) {
                typeKey = pt2->getBaseName();
            }
        }
        for (const auto& method : inst->getMethods()) {
            if (!method) continue;
            std::string mangled = "__inst_" + inst->getClassName() + "_" + typeKey + "_" + method->getName();
            nextFuncNameOverride_ = mangled;
            method->accept(*this);
        }
    }

    // Phase 1 of global-let support: declare one LLVM global per top-level `let`
    // BEFORE visiting functions so evaluateVariable can resolve references to them.
    // Also pre-declare __first_init_globals so visitInteractionDecl can call it from main().
    const auto& globalLets = node->getGlobalLets();
    if (!globalLets.empty()) {
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
        llvm::Type* i64Ty = llvm::Type::getInt64Ty(context_);
        llvm::Type* i1Ty  = llvm::Type::getInt1Ty(context_);
        for (const auto& glet : globalLets) {
            if (!glet) continue;
            // Use the native LLVM type so arithmetic works without boxing.
            llvm::Type* gletTy = ptrTy;
            if (auto* pt = dynamic_cast<ast::PrimitiveType*>(glet->getType())) {
                if (pt->getKind() == ast::PrimitiveType::Kind::Int)  gletTy = i64Ty;
                else if (pt->getKind() == ast::PrimitiveType::Kind::Bool) gletTy = i1Ty;
            }
            llvm::GlobalVariable* gv = new llvm::GlobalVariable(
                *module_, gletTy, /*isConst=*/false,
                llvm::GlobalValue::InternalLinkage,
                llvm::Constant::getNullValue(gletTy),
                "__glet." + glet->getName());
            globalLetVars_[glet->getName()] = gv;
        }
        // Pre-declare __first_init_globals so main() can call it before Phase 2 fills it.
        llvm::FunctionType* initFTy = llvm::FunctionType::get(
            llvm::Type::getVoidTy(context_), {}, false);
        llvm::Function::Create(initFTy, llvm::GlobalValue::InternalLinkage,
                               "__first_init_globals", module_.get());
    }

    // Generate IR for all regular functions and interactions
    for (const auto& func : node->getFunctions()) {
        func->accept(*this);
    }

    for (const auto& interaction : node->getInteractions()) {
        interaction->accept(*this);
    }

    // Generate IR for type declarations (if needed)
    // Type declarations typically don't generate IR directly,
    // but they may affect how other types are generated
    for (const auto& typeDecl : node->getTypeDecls()) {
        typeDecl->accept(*this);
    }

    // Phase 2 of global-let support: fill __first_init_globals() body after all function
    // declarations exist (closures in initializers may reference them).
    if (!globalLets.empty()) {
        llvm::Function* initFn = module_->getFunction("__first_init_globals");
        if (initFn && initFn->empty()) {
            llvm::BasicBlock* initBB = llvm::BasicBlock::Create(context_, "entry", initFn);
            builder_ = std::make_unique<llvm::IRBuilder<>>(initBB);
            builder_->SetInsertPoint(initBB);
            enterFunction(initFn);
            for (const auto& glet : globalLets) {
                if (!glet || !glet->getInitializer()) continue;
                llvm::Value* val = evaluateExpr(glet->getInitializer());
                auto git = globalLetVars_.find(glet->getName());
                if (val && git != globalLetVars_.end()) {
                    llvm::Type* gletTy = git->second->getValueType();
                    // Coerce value to the global's storage type if needed.
                    if (val->getType() != gletTy) {
                        if (gletTy->isPointerTy() && val->getType()->isIntegerTy())
                            val = builder_->CreateIntToPtr(val, gletTy, "glet.cast");
                        else if (gletTy->isIntegerTy() && val->getType()->isPointerTy())
                            val = builder_->CreatePtrToInt(val, gletTy, "glet.unbox");
                        else if (gletTy->isIntegerTy() && val->getType()->isIntegerTy())
                            val = builder_->CreateIntCast(val, gletTy, true, "glet.trunc");
                    }
                    builder_->CreateStore(val, git->second);
                }
            }
            builder_->CreateRetVoid();
            exitFunction();
            builder_ = std::make_unique<llvm::IRBuilder<>>(context_);
        }
    }

}

void IRGenerator::visitFunctionDecl(ast::FunctionDecl* node) {
    // Get function name (instance methods may have an override for mangling)
    std::string funcName = nextFuncNameOverride_.empty() ? node->getName() : nextFuncNameOverride_;
    nextFuncNameOverride_.clear();
    currentFunctionDecl_ = node;

    // Convert parameter types (generic params -> erased pointer when converting)
    std::vector<llvm::Type*> paramTypes;
    for (const auto& param : node->getParameters()) {
        llvm::Type* paramType = convertType(param->getType());
        if (!paramType) {
            currentFunctionDecl_ = nullptr;
            errorReporter_.error(
                node->getLocation(),
                "Failed to convert parameter type for function: " + funcName
            );
            return;
        }
        paramTypes.push_back(paramType);
    }

    // Convert return type
    llvm::Type* returnType = convertType(node->getReturnType());
    if (!returnType) {
        currentFunctionDecl_ = nullptr;
        errorReporter_.error(
            node->getLocation(),
            "Failed to convert return type for function: " + funcName
        );
        return;
    }
    
    // Create function type
    llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);
    
    // Determine linkage: exported functions are externally visible,
    // non-exported are internal (unless they're in the main module).
    // Signature (bodyless) and generic functions must be ExternalLinkage —
    // LLVM requires that declarations (no body) have external or weak linkage.
    bool isBodyless = node->isSignature() || !node->getGenericParams().empty();
    llvm::Function::LinkageTypes linkage = llvm::Function::InternalLinkage;
    if (isBodyless || node->isExported()) {
        linkage = llvm::Function::ExternalLinkage;
    } else if (module_->getName() == "main") {
        // Main module functions are externally visible by default
        linkage = llvm::Function::ExternalLinkage;
    }
    
    // Use existing declaration if present (e.g. created when generating a forward call in another function)
    llvm::Function* func = module_->getFunction(funcName);
    if (func && func->isDeclaration() && func->getFunctionType() == funcType) {
        func->setLinkage(linkage);
    } else {
        if (func && func->isDeclaration()) {
            func->eraseFromParent();
        }
        func = llvm::Function::Create(
            funcType,
            linkage,
            funcName,
            module_.get()
        );
    }

    // Phase 6.2: Pure function optimization - mark pointer args as readonly where valid.
    // Skip adding ReadOnly to the function itself: some LLVM versions reject FnAttr ReadOnly
    // (e.g. "Attribute 'readonly' does not apply to functions!"), especially with tail calls.
    if (node->getGenericParams().empty()) {
        for (auto& arg : func->args()) {
            if (arg.getType()->isPointerTy()) {
                arg.addAttr(llvm::Attribute::ReadOnly);
            }
        }
    }
    
    // Set parameter names
    unsigned idx = 0;
    for (auto& arg : func->args()) {
        if (idx < node->getParameters().size()) {
            arg.setName(node->getParameters()[idx]->getName());
        }
        idx++;
    }
    
    // Generic functions: emit declaration only; monomorphized versions get bodies at call sites
    if (!node->getGenericParams().empty()) {
        currentFunctionDecl_ = nullptr;
        return;
    }

    // Signature (bodyless) functions: emit declare only — extern or forward declarations
    if (node->isSignature()) {
        currentFunctionDecl_ = nullptr;
        return;
    }

    // Axiom: trusted proposition with no proof — emit stub returning i64 1 (proof-irrelevant)
    if (node->isAxiom()) {
        enterFunction(func);
        builder_->CreateRet(llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 1));
        exitFunction();
        currentFunctionDecl_ = nullptr;
        return;
    }

    // Generate function body
    enterFunction(func);
    
    // Create entry block
    llvm::BasicBlock* entryBlock = llvm::BasicBlock::Create(context_, "entry", func);
    builder_->SetInsertPoint(entryBlock);

    // NOTE (LLVM opaque pointers / LLVM 21):
    // IRBuilder::CreateAlloca consults DataLayout to compute alignment. With some LLVM builds,
    // certain types (notably involving opaque pointers / target extension types) can trigger
    // extremely slow or non-terminating alignment computation.
    // We avoid that by constructing allocas with an explicit conservative alignment.
    auto createAlloca = [&](llvm::Type* ty, const std::string& name) -> llvm::AllocaInst* {
        // 8-byte alignment is safe for all primitive scalars we use (i64/double/ptr).
        // It may be over-aligned for smaller types, which is fine for correctness.
        return new llvm::AllocaInst(ty, 0, nullptr, llvm::Align(8), name, entryBlock);
    };
    
    // Store parameters in local variables (need to allocate space for them)
    idx = 0;
    for (auto& arg : func->args()) {
        if (idx < node->getParameters().size()) {
            std::string paramName = node->getParameters()[idx]->getName();
            ast::Parameter* paramNode = node->getParameters()[idx].get();
            // Allocate space for parameter
            llvm::Type* paramType = arg.getType();
            llvm::AllocaInst* alloca = createAlloca(paramType, paramName);
            // Avoid DataLayout-driven alignment computation (can hang with some LLVM builds).
            builder_->CreateAlignedStore(&arg, alloca, llvm::Align(8));
            setVariable(paramName, alloca, paramType);
            // Register record metadata for record-typed parameters (so match and field access work)
            // paramType is pointer for records; get struct layout from AST record type
            ast::Type* paramAstType = paramNode->getType();
            if (auto* recType = dynamic_cast<ast::RecordType*>(paramAstType)) {
                llvm::Type* structTy = convertRecordType(recType);
                llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
                if (st) {
                    RecordMetadata meta;
                    meta.structType = st;
                    meta.alloca = alloca;
                    for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                    recordMetadata_[alloca] = meta;
                    recordMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0))] = meta;
                }
            } else if (auto* genType = dynamic_cast<ast::GenericType*>(paramAstType)) {
                auto it = typeDeclsMap_.find(genType->getName());
                if (it != typeDeclsMap_.end() && it->second) {
                    if (auto* recType = dynamic_cast<ast::RecordType*>(it->second)) {
                        llvm::Type* structTy = convertRecordType(recType);
                        llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
                        if (st) {
                            RecordMetadata meta;
                            meta.structType = st;
                            meta.alloca = alloca;
                            for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                            recordMetadata_[alloca] = meta;
                            recordMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0))] = meta;
                        }
                    }
                }
            } else if (auto* arrType = dynamic_cast<ast::ArrayType*>(paramAstType)) {
                llvm::Type* elemType = convertType(arrType->getElementType());
                if (!elemType) elemType = llvm::Type::getInt64Ty(context_);
                ArrayMetadata meta;
                meta.elementType = elemType;
                meta.alloca = nullptr; meta.size = 0; meta.lengthAlloca = nullptr;
                arrayMetadata_[alloca] = meta;
            } else if (auto* ptType = dynamic_cast<ast::ParameterizedType*>(paramAstType)) {
                if ((ptType->getBaseName() == "Array" || ptType->getBaseName() == "Vec")
                    && !ptType->getTypeArgs().empty()) {
                    llvm::Type* elemType = convertType(ptType->getTypeArgs()[0].get());
                    if (!elemType) elemType = llvm::Type::getInt64Ty(context_);
                    ArrayMetadata meta;
                    meta.elementType = elemType;
                    meta.alloca = nullptr; meta.size = 0; meta.lengthAlloca = nullptr;
                    arrayMetadata_[alloca] = meta;
                }
            }
        }
        idx++;
    }

    // Emit runtime refinement checks for parameters with refinement types
    std::vector<ast::Parameter*> paramPtrs;
    for (const auto& p : node->getParameters()) {
        paramPtrs.push_back(p.get());
    }
    emitRefinementChecksForParams(paramPtrs, func, entryBlock);
    
    // Generate statements
    const auto& body = node->getBody();
    bool hasReturn = false;
    for (const auto& stmt : body) {
        generateStatement(stmt.get());
        // Check if this was a return statement
        if (dynamic_cast<ast::ReturnStmt*>(stmt.get())) {
            hasReturn = true;
            // Don't break - continue to check for errors, but we know we have a return
        }
    }
    
    // If function doesn't have a return statement, add one
    if (!hasReturn) {
        if (returnType->isVoidTy()) {
            builder_->CreateRetVoid();
        } else {
            // Return default value for non-void functions
            if (returnType->isIntegerTy(64)) {
                builder_->CreateRet(llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true)));
            } else if (returnType->isDoubleTy()) {
                builder_->CreateRet(llvm::ConstantFP::get(context_, llvm::APFloat(0.0)));
            } else if (returnType->isIntegerTy(1)) {
                builder_->CreateRet(llvm::ConstantInt::get(context_, llvm::APInt(1, 0)));
            } else {
                // ptr, struct, or other types: use null/default (matches generateMonomorphizedBody)
                builder_->CreateRet(llvm::Constant::getNullValue(returnType));
            }
        }
    }

    currentFunctionDecl_ = nullptr;
    exitFunction();
}

void IRGenerator::visitInteractionDecl(ast::InteractionDecl* node) {
    // Interactions are similar to functions but allow side effects
    // For now, generate IR the same way as functions
    std::string funcName = node->getName();
    currentInteractionDecl_ = node;

    // Convert parameter types (generic params -> erased pointer when converting)
    std::vector<llvm::Type*> paramTypes;
    for (const auto& param : node->getParameters()) {
        llvm::Type* paramType = convertType(param->getType());
        if (!paramType) {
            currentInteractionDecl_ = nullptr;
            errorReporter_.error(
                node->getLocation(),
                "Failed to convert parameter type for interaction: " + funcName
            );
            return;
        }
        paramTypes.push_back(paramType);
    }

    // Convert return type
    llvm::Type* returnType = convertType(node->getReturnType());
    if (!returnType) {
        currentInteractionDecl_ = nullptr;
        errorReporter_.error(
            node->getLocation(),
            "Failed to convert return type for interaction: " + funcName
        );
        return;
    }

    // The C entry point must be `int main()`. Promote void @main to i32 @main.
    generatingMainEntry_ = (funcName == "main" && module_->getName() == "main" && returnType->isVoidTy());
    if (generatingMainEntry_) {
        returnType = llvm::Type::getInt32Ty(context_);
    }

    // Create function type
    llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);

    // Determine linkage: exported interactions are externally visible,
    // non-exported are internal (unless they're in the main module).
    // Signature (bodyless) interactions must be ExternalLinkage — LLVM requires
    // that declarations (no body) have external or weak linkage.
    bool isBodyless = node->isSignature() || !node->getGenericParams().empty();
    llvm::Function::LinkageTypes linkage = llvm::Function::InternalLinkage;
    if (isBodyless || node->isExported()) {
        linkage = llvm::Function::ExternalLinkage;
    } else if (module_->getName() == "main") {
        // Main module interactions are externally visible by default
        linkage = llvm::Function::ExternalLinkage;
    }
    
    // Create function
    llvm::Function* func = llvm::Function::Create(
        funcType,
        linkage,
        funcName,
        module_.get()
    );
    
    // Set parameter names
    unsigned idx = 0;
    for (auto& arg : func->args()) {
        if (idx < node->getParameters().size()) {
            arg.setName(node->getParameters()[idx]->getName());
        }
        idx++;
    }

    // Signature (bodyless) interactions: emit declare only
    if (node->isSignature()) {
        currentInteractionDecl_ = nullptr;
        return;
    }

    // Generate function body
    enterFunction(func);

    // Create entry block
    llvm::BasicBlock* entryBlock = llvm::BasicBlock::Create(context_, "entry", func);
    builder_->SetInsertPoint(entryBlock);

    // If there are global lets, call __first_init_globals() at the entry of main().
    if (generatingMainEntry_ && !globalLetVars_.empty()) {
        llvm::Function* initFn = module_->getFunction("__first_init_globals");
        if (initFn) builder_->CreateCall(initFn, {});
    }

    auto createAlloca = [&](llvm::Type* ty, const std::string& name) -> llvm::AllocaInst* {
        return new llvm::AllocaInst(ty, 0, nullptr, llvm::Align(8), name, entryBlock);
    };

    // Store parameters in local variables (allocate space for them)
    idx = 0;
    for (auto& arg : func->args()) {
        if (idx < node->getParameters().size()) {
            std::string paramName = node->getParameters()[idx]->getName();
            ast::Parameter* paramNode = node->getParameters()[idx].get();
            // Allocate space for parameter
            llvm::Type* paramType = arg.getType();
            llvm::AllocaInst* alloca = createAlloca(paramType, paramName);
            builder_->CreateAlignedStore(&arg, alloca, llvm::Align(8));
            setVariable(paramName, alloca, paramType);
            // Register record metadata for record-typed parameters (paramType is pointer for records)
            ast::Type* paramAstType = paramNode->getType();
            if (auto* recType = dynamic_cast<ast::RecordType*>(paramAstType)) {
                llvm::Type* structTy = convertRecordType(recType);
                llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
                if (st) {
                    RecordMetadata meta;
                    meta.structType = st;
                    meta.alloca = alloca;
                    for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                    recordMetadata_[alloca] = meta;
                    recordMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0))] = meta;
                }
            } else if (auto* genType = dynamic_cast<ast::GenericType*>(paramAstType)) {
                auto it = typeDeclsMap_.find(genType->getName());
                if (it != typeDeclsMap_.end() && it->second) {
                    if (auto* recType = dynamic_cast<ast::RecordType*>(it->second)) {
                        llvm::Type* structTy = convertRecordType(recType);
                        llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
                        if (st) {
                            RecordMetadata meta;
                            meta.structType = st;
                            meta.alloca = alloca;
                            for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                            recordMetadata_[alloca] = meta;
                            recordMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0))] = meta;
                        }
                    }
                }
            }
        }
        idx++;
    }
    
    // Emit runtime refinement checks for parameters with refinement types
    std::vector<ast::Parameter*> interactionParamPtrs;
    for (const auto& p : node->getParameters()) {
        interactionParamPtrs.push_back(p.get());
    }
    emitRefinementChecksForParams(interactionParamPtrs, func, entryBlock);
    
    // Generate statements
    const auto& body = node->getBody();
    bool hasReturn = false;
    for (const auto& stmt : body) {
        generateStatement(stmt.get());
        // Check if this was a return statement
        if (dynamic_cast<ast::ReturnStmt*>(stmt.get())) {
            hasReturn = true;
        }
    }
    
    // If function doesn't have a return statement, add one
    if (!hasReturn) {
        if (returnType->isVoidTy()) {
            builder_->CreateRetVoid();
        } else {
            // Return default value for non-void functions
            if (returnType->isIntegerTy(64)) {
                builder_->CreateRet(llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true)));
            } else if (returnType->isDoubleTy()) {
                builder_->CreateRet(llvm::ConstantFP::get(context_, llvm::APFloat(0.0)));
            } else if (returnType->isIntegerTy(1)) {
                builder_->CreateRet(llvm::ConstantInt::get(context_, llvm::APInt(1, 0)));
            } else {
                builder_->CreateRet(llvm::Constant::getNullValue(returnType));
            }
        }
    }

    currentInteractionDecl_ = nullptr;
    generatingMainEntry_ = false;
    exitFunction();
}

void IRGenerator::visitLiteralExpr(ast::LiteralExpr* node) {
    currentValue_ = evaluateLiteral(node);
}

void IRGenerator::visitBinaryExpr(ast::BinaryExpr* node) {
    currentValue_ = evaluateBinary(node);
}

void IRGenerator::visitUnaryExpr(ast::UnaryExpr* node) {
    currentValue_ = evaluateUnary(node);
}

void IRGenerator::visitVariableExpr(ast::VariableExpr* node) {
    currentValue_ = evaluateVariable(node);
}

void IRGenerator::visitFunctionCallExpr(ast::FunctionCallExpr* node) {
    // If the name refers to a local closure variable, invoke it as a closure
    if (closureVarNames_.count(node->getName())) {
        llvm::AllocaInst* closureAlloca = getVariable(node->getName());
        if (closureAlloca) {
            llvm::Value* closurePtr = builder_->CreateLoad(
                llvm::PointerType::get(context_, 0), closureAlloca, "closure.load");
            std::vector<llvm::Value*> args;
            for (const auto& argExpr : node->getArgs()) {
                llvm::Value* argVal = evaluateExpr(argExpr.get());
                if (!argVal) return;
                args.push_back(argVal);
            }
            // Default return type i64; covers Int, Bool, and erased generics
            llvm::Type* retType = llvm::Type::getInt64Ty(context_);
            currentValue_ = invokeClosure(closurePtr, args, retType);
            return;
        }
    }
    currentValue_ = evaluateFunctionCall(node, inTailContext_);
}

void IRGenerator::visitMethodCallExpr(ast::MethodCallExpr* node) {
    llvm::Value* receiver = evaluateExpr(node->getReceiver());
    if (!receiver) {
        return;
    }

    // Record field call: if receiver is a known record and methodName is a function field,
    // do field access + closure invocation instead of a named function call.
    // This is how h.query(sql), h.logMsg(msg), etc. work on Handler<E> values.
    {
        const std::string& methodName = node->getMethodName();
        auto mit = recordMetadata_.find(receiver);
        // Also try through alloca if receiver is a load
        if (mit == recordMetadata_.end()) {
            if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(node->getReceiver())) {
                llvm::AllocaInst* va = getVariable(varExpr->getName());
                if (va) mit = recordMetadata_.find(va);
            }
        }
        if (mit != recordMetadata_.end()) {
            const std::vector<std::string>& fieldNames = mit->second.fieldNames;
            size_t fieldIdx = fieldNames.size();
            for (size_t i = 0; i < fieldNames.size(); ++i) {
                if (fieldNames[i] == methodName) { fieldIdx = i; break; }
            }
            if (fieldIdx < fieldNames.size()) {
                // Load the closure pointer from the record field
                llvm::StructType* st = mit->second.structType;
                llvm::Value* base = mit->second.alloca ? mit->second.alloca : receiver;
                llvm::Value* fieldPtr = builder_->CreateStructGEP(st, base, static_cast<unsigned>(fieldIdx), "meth.field");
                llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
                llvm::Value* closurePtr = builder_->CreateLoad(ptrTy, fieldPtr, "meth.clos");
                // Extract funcptr and envptr from the closure struct {funcptr, envptr}
                llvm::StructType* closTy = llvm::StructType::get(context_, {ptrTy, ptrTy});
                llvm::Value* fpSlot = builder_->CreateStructGEP(closTy, closurePtr, 0, "meth.fp.slot");
                llvm::Value* funcptr = builder_->CreateLoad(ptrTy, fpSlot, "meth.fp");
                llvm::Value* epSlot  = builder_->CreateStructGEP(closTy, closurePtr, 1, "meth.ep.slot");
                llvm::Value* envptr  = builder_->CreateLoad(ptrTy, epSlot, "meth.ep");
                // Build arg list (without receiver — these are field-call args, not method args)
                std::vector<llvm::Value*> callArgs;
                for (const auto& argExpr : node->getArgs()) {
                    llvm::Value* av = evaluateExpr(argExpr.get());
                    if (av) callArgs.push_back(av);
                }
                // Invoke the closure: funcptr(envptr?, args...)
                // Build LLVM function type: (ptr?, arg0, arg1, ...) -> ptr
                std::vector<llvm::Type*> paramTys;
                llvm::Value* hasEnv = builder_->CreateICmpNE(
                    envptr, llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(ptrTy)), "has.ep");
                // We call via two paths: with env or without. Use a simple conditional.
                // Simpler: always pass env (the callClosure runtime uses it only when non-null).
                // Build a variadic-style call: funcptr(envptr, arg0, arg1, ...)
                std::vector<llvm::Type*> withEnvParamTys = {ptrTy};
                for (auto* av : callArgs) withEnvParamTys.push_back(av->getType());
                llvm::FunctionType* withEnvFt = llvm::FunctionType::get(ptrTy, withEnvParamTys, false);
                // If envptr is null, call without env; else call with env.
                llvm::BasicBlock* curBB = builder_->GetInsertBlock();
                llvm::Function* curFn   = curBB->getParent();
                llvm::BasicBlock* withEnvBB    = llvm::BasicBlock::Create(context_, "clos.env", curFn);
                llvm::BasicBlock* withoutEnvBB = llvm::BasicBlock::Create(context_, "clos.noenv", curFn);
                llvm::BasicBlock* mergeBB      = llvm::BasicBlock::Create(context_, "clos.merge", curFn);
                builder_->CreateCondBr(hasEnv, withEnvBB, withoutEnvBB);

                // With env path
                builder_->SetInsertPoint(withEnvBB);
                std::vector<llvm::Value*> withEnvArgs = {envptr};
                for (auto* av : callArgs) withEnvArgs.push_back(av);
                llvm::Value* withEnvResult = builder_->CreateCall(withEnvFt, funcptr, withEnvArgs, "clos.r.env");
                builder_->CreateBr(mergeBB);
                llvm::BasicBlock* withEnvEndBB = builder_->GetInsertBlock();

                // Without env path
                builder_->SetInsertPoint(withoutEnvBB);
                std::vector<llvm::Type*> noEnvParamTys;
                for (auto* av : callArgs) noEnvParamTys.push_back(av->getType());
                llvm::FunctionType* noEnvFt = llvm::FunctionType::get(ptrTy, noEnvParamTys, false);
                llvm::Value* noEnvResult = builder_->CreateCall(noEnvFt, funcptr, callArgs, "clos.r.noenv");
                builder_->CreateBr(mergeBB);
                llvm::BasicBlock* noEnvEndBB = builder_->GetInsertBlock();

                // Merge
                builder_->SetInsertPoint(mergeBB);
                llvm::PHINode* phi = builder_->CreatePHI(ptrTy, 2, "clos.result");
                phi->addIncoming(withEnvResult, withEnvEndBB);
                phi->addIncoming(noEnvResult, noEnvEndBB);
                currentValue_ = phi;
                return;
            }
        }
    }

    // Fallback for Handler<E> parameters: when receiver not in recordMetadata_ but the
    // method name is a user-defined effect op, treat it as a direct field-access + closure
    // call on the handler record. This handles `h.logMsg(msg)` where h is a parameter.
    {
        const std::string& methodName = node->getMethodName();
        if (userEffectOps_.count(methodName)) {
            for (const auto& [effName, opList] : effectDecls_) {
                for (size_t i = 0; i < opList.size(); ++i) {
                    if (opList[i] == methodName) {
                        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
                        std::vector<llvm::Type*> recFieldTys(opList.size(), ptrTy);
                        llvm::StructType* recTy = llvm::StructType::get(context_, recFieldTys);
                        llvm::Value* closureFieldPtr = builder_->CreateStructGEP(
                            recTy, receiver, static_cast<unsigned>(i), "h.field");
                        llvm::Value* closurePtr = builder_->CreateLoad(ptrTy, closureFieldPtr, "h.clos");
                        llvm::StructType* closTy = llvm::StructType::get(context_, {ptrTy, ptrTy});
                        llvm::Value* fpSlot = builder_->CreateStructGEP(closTy, closurePtr, 0, "h.fp.slot");
                        llvm::Value* funcptr = builder_->CreateLoad(ptrTy, fpSlot, "h.fp");
                        llvm::Value* epSlot  = builder_->CreateStructGEP(closTy, closurePtr, 1, "h.ep.slot");
                        llvm::Value* envptr  = builder_->CreateLoad(ptrTy, epSlot, "h.ep");
                        std::vector<llvm::Value*> callArgs;
                        for (const auto& argExpr : node->getArgs()) {
                            llvm::Value* av = evaluateExpr(argExpr.get());
                            if (av) callArgs.push_back(av);
                        }
                        llvm::BasicBlock* curBB = builder_->GetInsertBlock();
                        llvm::Function* curFn   = curBB->getParent();
                        llvm::BasicBlock* withEnvBB    = llvm::BasicBlock::Create(context_, "h.env", curFn);
                        llvm::BasicBlock* withoutEnvBB = llvm::BasicBlock::Create(context_, "h.noenv", curFn);
                        llvm::BasicBlock* mergeBB      = llvm::BasicBlock::Create(context_, "h.merge", curFn);
                        llvm::Value* hasEnv = builder_->CreateICmpNE(
                            envptr, llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(ptrTy)), "h.hasep");
                        builder_->CreateCondBr(hasEnv, withEnvBB, withoutEnvBB);
                        builder_->SetInsertPoint(withEnvBB);
                        std::vector<llvm::Type*> withEnvParamTys = {ptrTy};
                        for (auto* av : callArgs) withEnvParamTys.push_back(av->getType());
                        llvm::FunctionType* withEnvFt = llvm::FunctionType::get(ptrTy, withEnvParamTys, false);
                        std::vector<llvm::Value*> withEnvArgs = {envptr};
                        for (auto* av : callArgs) withEnvArgs.push_back(av);
                        llvm::Value* withEnvResult = builder_->CreateCall(withEnvFt, funcptr, withEnvArgs, "h.r.env");
                        builder_->CreateBr(mergeBB);
                        llvm::BasicBlock* withEnvEndBB = builder_->GetInsertBlock();
                        builder_->SetInsertPoint(withoutEnvBB);
                        std::vector<llvm::Type*> noEnvParamTys;
                        for (auto* av : callArgs) noEnvParamTys.push_back(av->getType());
                        llvm::FunctionType* noEnvFt = llvm::FunctionType::get(ptrTy, noEnvParamTys, false);
                        llvm::Value* noEnvResult = builder_->CreateCall(noEnvFt, funcptr, callArgs, "h.r.noenv");
                        builder_->CreateBr(mergeBB);
                        llvm::BasicBlock* noEnvEndBB = builder_->GetInsertBlock();
                        builder_->SetInsertPoint(mergeBB);
                        llvm::PHINode* phi = builder_->CreatePHI(ptrTy, 2, "h.result");
                        phi->addIncoming(withEnvResult, withEnvEndBB);
                        phi->addIncoming(noEnvResult, noEnvEndBB);
                        currentValue_ = phi;
                        return;
                    }
                }
            }
        }
    }

    std::vector<llvm::Value*> args;
    args.push_back(receiver);
    for (const auto& argExpr : node->getArgs()) {
        llvm::Value* argVal = evaluateExpr(argExpr.get());
        if (!argVal) {
            return;
        }
        args.push_back(argVal);
    }
    // Use resolved implementation function (e.g. optionMap) when set by type checker
    std::string funcName = node->hasImplFunctionName() ? node->getImplFunctionName() : node->getMethodName();
    currentValue_ = evaluateCallWithValues(funcName, args,
        &node->getInferredTypeArgs(), &node->getArgs(), node->getLocation(), false);
}

void IRGenerator::visitRangeExpr(ast::RangeExpr* node) {
    currentValue_ = evaluateRangeExpr(node);
}

void IRGenerator::visitArrayLiteralExpr(ast::ArrayLiteralExpr* node) {
    currentValue_ = evaluateArrayLiteral(node);
}

void IRGenerator::visitArrayIndexExpr(ast::ArrayIndexExpr* node) {
    currentValue_ = evaluateArrayIndex(node);
}

void IRGenerator::visitRecordLiteralExpr(ast::RecordLiteralExpr* node) {
    currentValue_ = evaluateRecordLiteral(node);
}

void IRGenerator::visitFieldAccessExpr(ast::FieldAccessExpr* node) {
    currentValue_ = evaluateFieldAccess(node);
}

void IRGenerator::visitConstructorExpr(ast::ConstructorExpr* node) {
    currentValue_ = evaluateConstructor(node);
}

void IRGenerator::visitMatchExpr(ast::MatchExpr* node) {
    currentValue_ = evaluateMatch(node);
}

void IRGenerator::visitLambdaExpr(ast::LambdaExpr* node) {
    currentValue_ = evaluateLambda(node);
}

void IRGenerator::visitAsyncExpr(ast::AsyncExpr* node) {
    llvm::Function* thunk = createTaskThunk(node->getOperand());
    if (thunk) {
        llvm::Function* spawnFn = getOrCreateTaskSpawn();
        llvm::Value* fnPtr = builder_->CreateBitCast(thunk, llvm::PointerType::get(context_, 0), "async.fnptr");
        currentValue_ = builder_->CreateCall(spawnFn, {fnPtr}, "async.handle");
    } else {
        currentValue_ = evaluateExpr(node->getOperand());
    }
}

void IRGenerator::visitAwaitExpr(ast::AwaitExpr* node) {
    llvm::Value* handle = evaluateExpr(node->getOperand());
    if (!handle) return;
    llvm::Function* joinFn = getOrCreateTaskJoin();
    llvm::Value* raw = builder_->CreateCall(joinFn, {handle}, "await.raw");
    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
    currentValue_ = builder_->CreatePtrToInt(raw, i64, "await.result");
}

void IRGenerator::visitSpawnExpr(ast::SpawnExpr* node) {
    llvm::Function* thunk = createTaskThunk(node->getOperand());
    if (thunk) {
        llvm::Function* spawnFn = getOrCreateTaskSpawn();
        llvm::Value* fnPtr = builder_->CreateBitCast(thunk, llvm::PointerType::get(context_, 0), "spawn.fnptr");
        currentValue_ = builder_->CreateCall(spawnFn, {fnPtr}, "spawn.handle");
    } else {
        currentValue_ = evaluateExpr(node->getOperand());
    }
}

void IRGenerator::visitJoinExpr(ast::JoinExpr* node) {
    llvm::Value* handle = evaluateExpr(node->getOperand());
    if (!handle) return;
    llvm::Function* joinFn = getOrCreateTaskJoin();
    llvm::Value* raw = builder_->CreateCall(joinFn, {handle}, "join.raw");
    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
    currentValue_ = builder_->CreatePtrToInt(raw, i64, "join.result");
}

void IRGenerator::visitSelectExpr(ast::SelectExpr* node) {
    // select { branches }: stub - run first branch's statement, return unit
    const auto& branches = node->getBranches();
    if (!branches.empty() && branches[0]->getStatement()) {
        generateStatement(branches[0]->getStatement());
    }
    currentValue_ = llvm::ConstantInt::get(context_, llvm::APInt(1, 0));
}

void IRGenerator::visitBlockExpr(ast::BlockExpr* node) {
    currentValue_ = evaluateBlockExpr(node);
}

void IRGenerator::visitIfExpr(ast::IfExpr* node) {
    currentValue_ = evaluateIfExpr(node);
}

void IRGenerator::visitPropagateExpr(ast::PropagateExpr* node) {
    if (!currentFunction_) { currentValue_ = nullptr; return; }

    llvm::Value* operand = evaluateExpr(node->getOperand());
    if (!operand) { currentValue_ = nullptr; return; }

    llvm::Type* i64Ty = llvm::Type::getInt64Ty(context_);
    llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);

    if (!operand->getType()->isPointerTy()) {
        errorReporter_.error(node->getLocation(), "'?' operator requires a Result<T,E> value");
        currentValue_ = nullptr;
        return;
    }
    llvm::Value* adtPtr = builder_->CreateBitCast(operand, ptrTy, "prop.ptr");

    // Determine LLVM types for Ok payload and Err payload
    llvm::Type* okLLVMTy = ptrTy;
    llvm::Type* errLLVMTy = ptrTy;
    if (node->getOkType()) {
        llvm::Type* t = convertType(node->getOkType());
        if (t && !t->isVoidTy()) okLLVMTy = t;
    }
    if (node->getErrType()) {
        llvm::Type* t = convertType(node->getErrType());
        if (t && !t->isVoidTy()) errLLVMTy = t;
    }

    auto [okAdtType, okTag] = getConstructorIndex("Ok");
    auto [errAdtType, errTag] = getConstructorIndex("Err");
    (void)okAdtType; (void)errAdtType;

    // Load tag: layout { i64 tag, payload_ptr }
    llvm::StructType* minAdtTy = createStructTypeSafe(context_, {i64Ty, ptrTy});
    llvm::Value* tagPtr = builder_->CreateStructGEP(minAdtTy, adtPtr, 0, "prop.tagptr");
    llvm::Value* tag = builder_->CreateAlignedLoad(i64Ty, tagPtr, llvm::Align(8), "prop.tag");
    llvm::Value* isOk = builder_->CreateICmpEQ(
        tag, llvm::ConstantInt::get(context_, llvm::APInt(64, okTag)), "prop.isok");

    llvm::BasicBlock* okBB   = llvm::BasicBlock::Create(context_, "prop.ok",   currentFunction_);
    llvm::BasicBlock* errBB  = llvm::BasicBlock::Create(context_, "prop.err",  currentFunction_);
    llvm::BasicBlock* contBB = llvm::BasicBlock::Create(context_, "prop.cont", currentFunction_);

    builder_->CreateCondBr(isOk, okBB, errBB);

    // Ok branch: extract Ok(v) payload
    builder_->SetInsertPoint(okBB);
    llvm::StructType* okPayTy  = createStructTypeSafe(context_, {okLLVMTy});
    llvm::StructType* okFull   = createStructTypeSafe(context_, {i64Ty, okPayTy});
    llvm::Value* okPayPtr  = builder_->CreateStructGEP(okFull, adtPtr, 1, "prop.okpay");
    llvm::Value* okValPtr  = builder_->CreateStructGEP(okPayTy, okPayPtr, 0, "prop.okvalptr");
    llvm::Value* okVal     = builder_->CreateAlignedLoad(okLLVMTy, okValPtr, llvm::Align(8), "prop.okval");
    llvm::BasicBlock* okEndBB = builder_->GetInsertBlock();
    builder_->CreateBr(contBB);

    // Err branch: extract Err(e) payload, construct Err(e) for outer Result, early-return
    builder_->SetInsertPoint(errBB);
    llvm::StructType* errPayTy = createStructTypeSafe(context_, {errLLVMTy});
    llvm::StructType* errFull  = createStructTypeSafe(context_, {i64Ty, errPayTy});
    llvm::Value* errPayPtr = builder_->CreateStructGEP(errFull, adtPtr, 1, "prop.errpay");
    llvm::Value* errValPtr = builder_->CreateStructGEP(errPayTy, errPayPtr, 0, "prop.errvalptr");
    llvm::Value* errVal    = builder_->CreateAlignedLoad(errLLVMTy, errValPtr, llvm::Align(8), "prop.errval");

    // Build Err(e) to return
    llvm::StructType* retErrPayTy  = createStructTypeSafe(context_, {errLLVMTy});
    llvm::StructType* retErrFull   = createStructTypeSafe(context_, {i64Ty, retErrPayTy});
    const llvm::DataLayout& DL = module_->getDataLayout();
    uint64_t errSize = DL.getTypeAllocSize(retErrFull);
    llvm::Value* rawErrPtr = builder_->CreateCall(
        getOrCreateFirstAlloc(),
        {llvm::ConstantInt::get(i64Ty, errSize)},
        "prop.newerre"
    );
    llvm::Value* errStructPtr2 = builder_->CreateBitCast(rawErrPtr, ptrTy, "prop.erradt");
    llvm::Value* errTagPtr2 = builder_->CreateStructGEP(retErrFull, errStructPtr2, 0, "prop.errtagptr");
    builder_->CreateAlignedStore(
        llvm::ConstantInt::get(context_, llvm::APInt(64, errTag)),
        errTagPtr2, llvm::Align(8));
    llvm::Value* errPayloadPtr2 = builder_->CreateStructGEP(retErrFull, errStructPtr2, 1, "prop.errpayptr");
    llvm::Value* errField0Ptr   = builder_->CreateStructGEP(retErrPayTy, errPayloadPtr2, 0, "prop.errfield");
    builder_->CreateAlignedStore(errVal, errField0Ptr, llvm::Align(8));
    llvm::Value* retErrVal = builder_->CreateBitCast(rawErrPtr, ptrTy, "prop.errret");
    builder_->CreateRet(retErrVal);

    // Continue block: PHI must be first instruction
    builder_->SetInsertPoint(contBB);
    llvm::PHINode* phi = builder_->CreatePHI(okLLVMTy, 1, "prop.result");
    phi->addIncoming(okVal, okEndBB);
    currentValue_ = phi;
}

void IRGenerator::visitByExpr(ast::ByExpr* node) {
    // Proof terms have no runtime content — emit a type-matched zero/null constant.
    if (currentFunctionDecl_) {
        auto* retTy = currentFunctionDecl_->getReturnType();
        if (retTy) {
            if (dynamic_cast<ast::EqType*>(retTy)) {
                currentValue_ = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 1);
                return;
            }
            if (llvm::Type* llvmRetTy = convertType(retTy)) {
                currentValue_ = llvm::Constant::getNullValue(llvmRetTy);
                return;
            }
        }
    }
    currentValue_ = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 1);
}

void IRGenerator::visitTacticBlockExpr(ast::TacticBlockExpr* /*node*/) {
    // Tactic blocks are proof-irrelevant at runtime.
    // Emit a type-matched zero/null constant so the LLVM return instruction
    // agrees with the function's declared return type.
    if (currentFunctionDecl_) {
        auto* retTy = currentFunctionDecl_->getReturnType();
        if (retTy) {
            if (dynamic_cast<ast::EqType*>(retTy)) {
                // Propositional equality — canonical proof-irrelevant i64 1.
                currentValue_ = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 1);
                return;
            }
            // Any other Prop-sorted type (Or, And, Exists, …): emit null/zero of
            // the correct LLVM type so the verifier accepts the ret instruction.
            if (llvm::Type* llvmRetTy = convertType(retTy)) {
                currentValue_ = llvm::Constant::getNullValue(llvmRetTy);
                return;
            }
        }
    }
    // Fallback: generic proof-irrelevant i64 1.
    currentValue_ = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 1);
}

void IRGenerator::visitForInStmt(ast::ForInStmt* node) {
    generateForInStmt(node);
}

void IRGenerator::visitSelectStmt(ast::SelectStmt* node) {
    // Handled by generateStatement
}

void IRGenerator::visitLoopStmt(ast::LoopStmt* node) {
    generateLoopStmt(node);
}

void IRGenerator::visitBreakStmt(ast::BreakStmt* node) {
    generateBreakStmt(node);
}

void IRGenerator::visitVariableDecl(ast::VariableDecl* node) {
    // Handled by generateStatement
}

void IRGenerator::visitReturnStmt(ast::ReturnStmt* node) {
    // Handled by generateStatement
}

void IRGenerator::visitExprStmt(ast::ExprStmt* node) {
    // Handled by generateStatement
}

llvm::Type* IRGenerator::convertType(ast::Type* type) {
    if (!type) {
        return nullptr;
    }
    // Break recursion cycles (e.g. substitute T -> type that eventually refers back to T)
    if (convertingTypes_.count(type)) {
        return llvm::PointerType::get(context_, 0);
    }
    struct Guard {
        IRGenerator* g;
        ast::Type* t;
        ~Guard() { if (g && t) g->convertingTypes_.erase(t); }
    };
    convertingTypes_.insert(type);
    Guard guard{this, type};
    
    // Dispatch to specific type converters
    if (auto* primType = dynamic_cast<ast::PrimitiveType*>(type)) {
        return convertPrimitiveType(primType);
    } else if (auto* arrType = dynamic_cast<ast::ArrayType*>(type)) {
        return convertArrayType(arrType);
    } else if (auto* recType = dynamic_cast<ast::RecordType*>(type)) {
        // Records are passed/returned by pointer in LLVM
        llvm::Type* structTy = convertRecordType(recType);
        return structTy ? llvm::PointerType::get(context_, 0) : nullptr;
    } else if (auto* adtType = dynamic_cast<ast::ADTType*>(type)) {
        return convertADTType(adtType);
    } else if (auto* genType = dynamic_cast<ast::GenericType*>(type)) {
        const std::string& name = genType->getName();
        // When generating a monomorphized body, substitute generic params with concrete types
        if (currentTypeSubst_) {
            auto it = currentTypeSubst_->find(name);
            if (it != currentTypeSubst_->end() && it->second) {
                return convertType(it->second);
            }
        }
        // Resolve type alias / sum type name from type declarations
        auto it = typeDeclsMap_.find(name);
        if (it != typeDeclsMap_.end() && it->second) {
            return convertType(it->second);
        }
        // Type parameter of current generic function/interaction
        if (currentFunctionDecl_) {
            for (const auto& gp : currentFunctionDecl_->getGenericParams()) {
                if (gp.name == name) {
                    // PropSort params compile to zero-size struct (proof erased)
                    if (gp.kind == ast::GenericParamKind::PropSort)
                        return llvm::StructType::get(context_);
                    return llvm::PointerType::get(context_, 0);
                }
            }
        }
        if (currentInteractionDecl_) {
            for (const auto& gp : currentInteractionDecl_->getGenericParams()) {
                if (gp.name == name) {
                    if (gp.kind == ast::GenericParamKind::PropSort)
                        return llvm::StructType::get(context_);
                    return llvm::PointerType::get(context_, 0);
                }
            }
        }
        // Unsubstituted generic (e.g. when generating external decl for some<T>, optionMap<A,B>): use opaque ptr
        return llvm::PointerType::get(context_, 0);
    } else if (dynamic_cast<ast::EqType*>(type)) {
        // EqType: proof-irrelevant propositional equality; always i64 1 at runtime
        return llvm::Type::getInt64Ty(context_);
    } else if (dynamic_cast<ast::PropType*>(type)) {
        // Prop sort: proof-irrelevant, erased at runtime; represent as zero-size struct (Unit)
        return llvm::StructType::get(context_);
    } else if (dynamic_cast<ast::UniverseType*>(type)) {
        // Universe types (Type, Type u) are erased at runtime; represent as zero-size struct (Unit)
        return llvm::StructType::get(context_);
    } else if (auto* paramType = dynamic_cast<ast::ParameterizedType*>(type)) {
        return convertParameterizedType(paramType);
    } else if (auto* refType = dynamic_cast<ast::RefinementType*>(type)) {
        // Refinement types have the same LLVM representation as their base type.
        // Runtime check is emitted at function entry.
        return convertType(refType->getBaseType());
    } else if (auto* idxType = dynamic_cast<ast::IndexedType*>(type)) {
        // Indexed types (e.g. Vector[n], Array<Int>[n]) have the same LLVM representation as base type.
        // Indices are used only for type-checking / dependent typing.
        return convertType(idxType->getBaseType());
    } else if (auto* piType = dynamic_cast<ast::DependentFunctionType*>(type)) {
        // Pi type (x: A) -> B: same representation as function(A) -> B (one parameter).
        llvm::Type* paramTy = convertType(piType->getParamType());
        llvm::Type* returnTy = convertType(piType->getReturnType());
        if (!paramTy || !returnTy) {
            return nullptr;
        }
        (void)llvm::FunctionType::get(returnTy, {paramTy}, false);
        return llvm::PointerType::get(context_, 0);
    } else if (auto* sigmaType = dynamic_cast<ast::DependentPairType*>(type)) {
        // Sigma type (x: A) * B: struct { A; B } (first component, second component).
        llvm::Type* varTy = convertType(sigmaType->getVarType());
        llvm::Type* bodyTy = convertType(sigmaType->getBodyType());
        if (!varTy || !bodyTy) {
            return nullptr;
        }
        return createStructTypeSafe(context_, std::vector<llvm::Type*>{varTy, bodyTy});
    } else if (auto* forallType = dynamic_cast<ast::ForallType*>(type)) {
        // Forall T U. Body: representation is the body type (instantiation happens at use sites).
        // If body contains unsubstituted generics, convertType will fail.
        return convertType(forallType->getBodyType());
    } else if (auto* exType = dynamic_cast<ast::ExistentialType*>(type)) {
        // Existential exists x: A. B: struct { A; B } (witness/value pair; B may depend on x).
        llvm::Type* varTy = convertType(exType->getVarType());
        llvm::Type* bodyTy = convertType(exType->getBodyType());
        if (!varTy || !bodyTy) {
            return nullptr;
        }
        return createStructTypeSafe(context_, std::vector<llvm::Type*>{varTy, bodyTy});
    } else if (auto* funcType = dynamic_cast<ast::FunctionType*>(type)) {
        // function(A) -> B: function pointer (opaque ptr for simplicity; params/return may contain generics)
        std::vector<llvm::Type*> paramTys;
        for (const auto& p : funcType->getParamTypes()) {
            if (!p) continue;
            llvm::Type* pt = convertType(p.get());
            if (!pt) return nullptr;
            paramTys.push_back(pt);
        }
        llvm::Type* retTy = funcType->getReturnType() ? convertType(funcType->getReturnType()) : llvm::Type::getVoidTy(context_);
        if (!retTy) return nullptr;
        (void)llvm::FunctionType::get(retTy, paramTys, false);
        return llvm::PointerType::get(context_, 0);
    }
    
    errorReporter_.error(
        type->getLocation(),
        "Unsupported type for IR generation"
    );
    return nullptr;
}

llvm::Type* IRGenerator::convertPrimitiveType(ast::PrimitiveType* type) {
    switch (type->getKind()) {
        case ast::PrimitiveType::Kind::Int:
            return llvm::Type::getInt64Ty(context_);
        case ast::PrimitiveType::Kind::Float:
            return llvm::Type::getDoubleTy(context_);
        case ast::PrimitiveType::Kind::Bool:
            return llvm::Type::getInt1Ty(context_);
        case ast::PrimitiveType::Kind::String:
            // String is a pointer to runtime string type
            // Use an opaque pointer for LLVM opaque-pointer mode (LLVM 15+ / 17+).
            return llvm::PointerType::get(context_, 0);
        case ast::PrimitiveType::Kind::Char:
            // 32-bit Unicode scalar value (UTF-32)
            return llvm::Type::getInt32Ty(context_);
        case ast::PrimitiveType::Kind::Unit:
            return llvm::Type::getVoidTy(context_);
        case ast::PrimitiveType::Kind::Null:
            return llvm::PointerType::get(context_, 0);  // null is represented as null pointer
        case ast::PrimitiveType::Kind::ArrayBuf:
            return llvm::PointerType::get(context_, 0);  // pointer to [length][data] block
        default:
            return nullptr;
    }
}

llvm::Type* IRGenerator::convertArrayType(ast::ArrayType* type) {
    // Arrays are represented as pointers to runtime array objects
    // Use an opaque pointer for LLVM opaque-pointer mode.
    // (We track element types separately via metadata/maps where needed.)
    return llvm::PointerType::get(context_, 0);
}

llvm::Type* IRGenerator::convertParameterizedType(ast::ParameterizedType* type) {
    if (!type) {
        return nullptr;
    }
    
    std::string baseName = type->getBaseName();
    const auto& typeArgs = type->getTypeArgs();
    
    // Handle built-in parameterized types
    // Fin<n> is backed by Int at runtime — just i64
    if (baseName == "Fin") {
        return llvm::Type::getInt64Ty(context_);
    }
    // Vec<T, n> is backed by Array<T> at runtime
    if (baseName == "Vec" && typeArgs.size() >= 1) {
        auto elementType = copyType(typeArgs[0].get());
        if (elementType) {
            ast::ArrayType arrType(type->getLocation(), std::move(elementType));
            return convertArrayType(&arrType);
        }
    }
    // Array<T> - should be handled as ArrayType, but if we get it as ParameterizedType,
    // convert it to ArrayType and then to LLVM type
    if (baseName == "Array" && typeArgs.size() == 1) {
        // Convert ParameterizedType to ArrayType
        auto elementType = copyType(typeArgs[0].get());
        if (elementType) {
            ast::ArrayType arrType(type->getLocation(), std::move(elementType));
            return convertArrayType(&arrType);
        }
    }
    
    // User-defined generic types (e.g. List<T>, Set<T>): use base ADT for representation.
    // All ADTs use the same LLVM layout (tag + payload), so we avoid substituteType here
    // to prevent dynamic_cast on a temporary substituted type (possible use-after-free).
    auto pit = typeDeclParamsMap_.find(baseName);
    if (pit != typeDeclParamsMap_.end() && !pit->second.empty()) {
        auto it = typeDeclsMap_.find(baseName);
        if (it != typeDeclsMap_.end() && it->second) {
            const std::vector<std::string>& params = pit->second;
            if (params.size() != typeArgs.size()) {
                errorReporter_.error(
                    type->getLocation(),
                    "Type '" + baseName + "' expects " + std::to_string(params.size()) +
                    " type argument(s), got " + std::to_string(typeArgs.size()));
                return nullptr;
            }
            ast::Type* baseType = it->second;
            if (dynamic_cast<ast::ADTType*>(baseType)) {
                // If any type arg is a generic param of the current function, use erased ptr so return/param types match
                auto isCurrentGenericParam = [this](ast::Type* t) {
                    auto* g = dynamic_cast<ast::GenericType*>(t);
                    if (!g) return false;
                    const std::string& n = g->getName();
                    if (currentFunctionDecl_)
                        for (const auto& gp : currentFunctionDecl_->getGenericParams())
                            if (gp.name == n) return true;
                    if (currentInteractionDecl_)
                        for (const auto& gp : currentInteractionDecl_->getGenericParams())
                            if (gp.name == n) return true;
                    return false;
                };
                for (const auto& arg : typeArgs) {
                    if (arg.get() && isCurrentGenericParam(arg.get()))
                        return llvm::PointerType::get(context_, 0);
                }
                return convertType(baseType);
            }
        }
    }

    // Optional/union T | null: use the non-null type so match (Cons => h, Nil => null) returns i64 (null -> 0)
    if (typeArgs.size() == 2) {
        // Only trigger the T|Null optional pattern when exactly one arg is Null and one is not.
        // Vec<T, n> has two non-Null args (T and $nat_ref:n) and must NOT be matched here.
        ast::Type* nullArg = nullptr;
        ast::Type* valueArg = nullptr;
        for (const auto& a : typeArgs) {
            if (!a.get()) continue;
            auto* p = dynamic_cast<ast::PrimitiveType*>(a.get());
            if (p && p->getKind() == ast::PrimitiveType::Kind::Null)
                nullArg = a.get();
            else
                valueArg = a.get();
        }
        if (nullArg && valueArg) {
            llvm::Type* vt = convertType(valueArg);
            if (vt) return vt;
        }
    }

    // For other parameterized types (Option<T>, Result<T, E>, etc.),
    // treat as ADTs (tagged unions) with opaque payload
    bool allConcrete = true;
    for (const auto& arg : typeArgs) {
        if (dynamic_cast<ast::GenericType*>(arg.get())) {
            allConcrete = false;
            break;
        }
    }
    if (!allConcrete) {
        // Generic args (e.g. Option<B>): use opaque pointer so external decls and calls work; layout is same as concrete Option<T>
        return llvm::PointerType::get(context_, 0);
    }
    // Use ptr to match constructor convention (struct built in alloca, returned as ptr)
    return llvm::PointerType::get(context_, 0);
}

llvm::Type* IRGenerator::convertRecordType(ast::RecordType* type) {
    // Records are represented as LLVM struct types (caller passes by pointer; callee may load for by-value param)
    std::vector<llvm::Type*> fieldTypes;
    for (const auto& field : type->getFields()) {
        llvm::Type* fieldType = convertType(field->getType());
        if (!fieldType) {
            errorReporter_.error(
                field->getLocation(),
                "Failed to convert record field type: " + field->getName()
            );
            return nullptr;
        }
        fieldTypes.push_back(fieldType);
    }
    return createStructTypeSafe(context_, fieldTypes);
}

llvm::Type* IRGenerator::convertADTType(ast::ADTType* type) {
    // ADTs are represented as pointer to tagged union (matches constructor return convention)
    // Structure in memory: { tag: i64, payload: union of all constructor argument types }
    return llvm::PointerType::get(context_, 0);
}

void IRGenerator::enterFunction(llvm::Function* func) {
    currentFunction_ = func;
    localVars_.clear();
    localVarTypes_.clear();
    currentFunctionVarDecls_.clear();
    closureVarNames_.clear();
}

void IRGenerator::exitFunction() {
    currentFunction_ = nullptr;
    localVars_.clear();
    localVarTypes_.clear();
    currentFunctionVarDecls_.clear();
    closureVarNames_.clear();
    refinementVarOverrides_.clear();
    arrayMetadata_.clear();
    // Keep recordMetadata_ across exit so that when we return from nested codegen (e.g. evaluating
    // makeR() inside test()'s variable init), test()'s later registration for closeRes is still
    // the only one we need; we clear at start of visitProgram to avoid unbounded growth.
    // recordMetadata_.clear();
}

llvm::AllocaInst* IRGenerator::getVariable(const std::string& name) {
    auto overrideIt = refinementVarOverrides_.find(name);
    if (overrideIt != refinementVarOverrides_.end()) {
        return overrideIt->second;
    }
    auto it = localVars_.find(name);
    if (it != localVars_.end()) {
        return it->second;
    }
    return nullptr;
}

void IRGenerator::pushRefinementBinding(const std::string& varName, llvm::AllocaInst* alloca, llvm::Type* type) {
    refinementVarOverrides_[varName] = alloca;
    localVarTypes_[varName] = type;
}

void IRGenerator::popRefinementBinding(const std::string& varName) {
    refinementVarOverrides_.erase(varName);
    localVarTypes_.erase(varName);
}

llvm::Function* IRGenerator::getOrCreateFirstAlloc() {
    llvm::Function* f = module_->getFunction("first_alloc");
    if (f) return f;
    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
    llvm::Type* ptr = llvm::PointerType::get(context_, 0);
    return llvm::Function::Create(
        llvm::FunctionType::get(ptr, {i64}, false),
        llvm::Function::ExternalLinkage,
        "first_alloc",
        module_.get());
}

llvm::Function* IRGenerator::getOrCreateTaskSpawn() {
    llvm::Function* f = module_->getFunction("first_task_spawn");
    if (f) return f;
    llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
    return llvm::Function::Create(
        llvm::FunctionType::get(i8ptr, {i8ptr}, false),
        llvm::Function::ExternalLinkage,
        "first_task_spawn",
        module_.get());
}

llvm::Function* IRGenerator::getOrCreateTaskJoin() {
    llvm::Function* f = module_->getFunction("first_task_join");
    if (f) return f;
    llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
    return llvm::Function::Create(
        llvm::FunctionType::get(i8ptr, {i8ptr}, false),
        llvm::Function::ExternalLinkage,
        "first_task_join",
        module_.get());
}

static llvm::Function* getOrCreateChannelFn(llvm::Module* mod, llvm::LLVMContext& ctx,
                                            const char* name, llvm::FunctionType* ty) {
    llvm::Function* f = mod->getFunction(name);
    if (f) return f;
    return llvm::Function::Create(ty, llvm::Function::ExternalLinkage, name, mod);
}

// first_channel_new() -> void*
static llvm::Function* getOrCreateChannelNew(llvm::Module* mod, llvm::LLVMContext& ctx) {
    llvm::Type* ptrTy = llvm::PointerType::get(ctx, 0);
    auto* ft = llvm::FunctionType::get(ptrTy, {}, false);
    return getOrCreateChannelFn(mod, ctx, "first_channel_new", ft);
}
// first_channel_send(ch: void*, val: void*) -> void
static llvm::Function* getOrCreateChannelSend(llvm::Module* mod, llvm::LLVMContext& ctx) {
    llvm::Type* ptrTy = llvm::PointerType::get(ctx, 0);
    auto* ft = llvm::FunctionType::get(llvm::Type::getVoidTy(ctx), {ptrTy, ptrTy}, false);
    return getOrCreateChannelFn(mod, ctx, "first_channel_send", ft);
}
// first_channel_recv(ch: void*) -> void*
static llvm::Function* getOrCreateChannelRecv(llvm::Module* mod, llvm::LLVMContext& ctx) {
    llvm::Type* ptrTy = llvm::PointerType::get(ctx, 0);
    auto* ft = llvm::FunctionType::get(ptrTy, {ptrTy}, false);
    return getOrCreateChannelFn(mod, ctx, "first_channel_recv", ft);
}
// first_channel_try_recv(ch: void*) -> void*  (NULL if empty)
static llvm::Function* getOrCreateChannelTryRecv(llvm::Module* mod, llvm::LLVMContext& ctx) {
    llvm::Type* ptrTy = llvm::PointerType::get(ctx, 0);
    auto* ft = llvm::FunctionType::get(ptrTy, {ptrTy}, false);
    return getOrCreateChannelFn(mod, ctx, "first_channel_try_recv", ft);
}
// first_channel_select(channels: ptr, n: i32, out: ptr, nonblocking: i32) -> i32
static llvm::Function* getOrCreateChannelSelect(llvm::Module* mod, llvm::LLVMContext& ctx) {
    if (auto* f = mod->getFunction("first_channel_select")) return f;
    llvm::Type* ptrTy = llvm::PointerType::get(ctx, 0);
    llvm::Type* i32Ty = llvm::Type::getInt32Ty(ctx);
    auto* ft = llvm::FunctionType::get(i32Ty, {ptrTy, i32Ty, ptrTy, i32Ty}, false);
    return llvm::Function::Create(ft, llvm::Function::ExternalLinkage, "first_channel_select", mod);
}

llvm::Function* IRGenerator::createTaskThunk(ast::Expr* operand) {
    ast::FunctionCallExpr* call = dynamic_cast<ast::FunctionCallExpr*>(operand);
    if (!call || !call->getArgs().empty()) {
        return nullptr;
    }
    const std::string& name = call->getName();
    llvm::Function* callee = module_->getFunction(name);
    if (!callee || callee->isDeclaration()) {
        return nullptr;
    }
    ast::Type* returnAstType = nullptr;
    if (currentProgram_) {
        for (const auto& in : currentProgram_->getInteractions()) {
            if (in && in->getName() == name) {
                returnAstType = in->getReturnType();
                break;
            }
        }
        if (!returnAstType) {
            for (const auto& fn : currentProgram_->getFunctions()) {
                if (fn && fn->getName() == name) {
                    returnAstType = fn->getReturnType();
                    break;
                }
            }
        }
    }
    if (!returnAstType) {
        return nullptr;
    }
    llvm::Type* retLlvm = convertType(returnAstType);
    if (!retLlvm) {
        return nullptr;
    }
    llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
    llvm::FunctionType* thunkType = llvm::FunctionType::get(i8ptr, {}, false);
    std::string thunkName = "__first_spawn_thunk_" + std::to_string(spawnThunkCounter_++);
    llvm::Function* thunk = llvm::Function::Create(
        thunkType,
        llvm::Function::PrivateLinkage,
        thunkName,
        module_.get());
    llvm::BasicBlock* savedBlock = builder_->GetInsertBlock();
    llvm::BasicBlock* entry = llvm::BasicBlock::Create(context_, "entry", thunk);
    builder_->SetInsertPoint(entry);
    llvm::Value* callResult = builder_->CreateCall(callee, {}, "thunk.call");
    llvm::Value* asPtr = nullptr;
    if (retLlvm->isIntegerTy(64)) {
        asPtr = builder_->CreateIntToPtr(callResult, i8ptr, "thunk.asptr");
    } else if (retLlvm->isVoidTy()) {
        asPtr = llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(i8ptr));
    } else if (retLlvm->isPointerTy()) {
        asPtr = builder_->CreateBitCast(callResult, i8ptr, "thunk.asptr");
    } else {
        thunk->eraseFromParent();
        builder_->SetInsertPoint(savedBlock);
        return nullptr;
    }
    builder_->CreateRet(asPtr);
    builder_->SetInsertPoint(savedBlock);
    return thunk;
}

void IRGenerator::emitRefinementChecksForParams(const std::vector<ast::Parameter*>& params, llvm::Function* func, llvm::BasicBlock* entryBlock) {
    llvm::BasicBlock* currentBlock = entryBlock;
    // Look up (or declare once) the external runtime symbol.
    llvm::FunctionType* failFnType = llvm::FunctionType::get(
        llvm::Type::getVoidTy(context_),
        llvm::PointerType::get(context_, 0),
        false
    );
    llvm::Function* refinementFailFn = llvm::cast<llvm::Function>(
        module_->getOrInsertFunction("__first_refinement_fail", failFnType).getCallee()
    );
    for (ast::Parameter* param : params) {
        ast::Type* paramType = param->getType();
        auto* refType = dynamic_cast<ast::RefinementType*>(paramType);
        if (!refType || !refType->getPredicate()) {
            continue;
        }
        const std::string& paramName = param->getName();
        const std::string& refinementVarName = refType->getVariableName();
        llvm::AllocaInst* paramAlloca = getVariable(paramName);
        if (!paramAlloca) {
            continue;
        }
        bool needOverride = (paramName != refinementVarName);
        if (needOverride) {
            llvm::Type* baseLlvmType = convertType(refType->getBaseType());
            pushRefinementBinding(refinementVarName, paramAlloca, baseLlvmType);
        }
        llvm::Value* predVal = evaluateExpr(refType->getPredicate());
        if (needOverride) {
            popRefinementBinding(refinementVarName);
        }
        if (!predVal) {
            continue;
        }
        if (!predVal->getType()->isIntegerTy(1)) {
            errorReporter_.error(
                refType->getPredicate()->getLocation(),
                "Refinement predicate must be of type Bool"
            );
            continue;
        }
        // Build error message: function 'foo', parameter 'n' at file:line:col
        std::ostringstream msg;
        msg << "function '" << func->getName().str() << "', parameter '" << paramName << "'";
        const SourceLocation& loc = param->getLocation();
        if (!loc.getFile().empty() || loc.getLine() > 0) {
            msg << " at ";
            if (!loc.getFile().empty()) {
                msg << loc.getFile();
            }
            if (loc.getLine() > 0) {
                if (!loc.getFile().empty()) msg << ":";
                msg << loc.getLine() << ":" << loc.getColumn();
            }
        }
        std::string messageStr = msg.str();
        llvm::BasicBlock* failBlock = llvm::BasicBlock::Create(context_, "refinement.fail", func);
        llvm::BasicBlock* nextBlock = llvm::BasicBlock::Create(context_, "refinement.cont", func);
        builder_->SetInsertPoint(currentBlock);
        builder_->CreateCondBr(predVal, nextBlock, failBlock);
        builder_->SetInsertPoint(failBlock);
        llvm::Value* msgPtr = builder_->CreateGlobalString(messageStr, "refinement.fail.msg", 0);
        builder_->CreateCall(refinementFailFn, msgPtr);
        builder_->CreateUnreachable();
        currentBlock = nextBlock;
    }
    builder_->SetInsertPoint(currentBlock);
}

void IRGenerator::setVariable(const std::string& name, llvm::AllocaInst* value, llvm::Type* type) {
    localVars_[name] = value;
    if (type) {
        localVarTypes_[name] = type;
    } else if (value) {
        // Fallback: try to get type from alloca
        localVarTypes_[name] = value->getAllocatedType();
    }
}

llvm::Value* IRGenerator::getDefaultValue(llvm::Type* type) {
    if (!type) {
        return nullptr;
    }
    
    if (type->isIntegerTy(64)) {
        return llvm::ConstantInt::get(context_, llvm::APInt(64, 0));
    } else if (type->isDoubleTy()) {
        return llvm::ConstantFP::get(context_, llvm::APFloat(0.0));
    } else if (type->isIntegerTy(1)) {
        return llvm::ConstantInt::get(context_, llvm::APInt(1, 0));
    } else if (type->isVoidTy()) {
        return nullptr;
    } else if (type->isPointerTy()) {
        return llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(type));
    }
    
    // Default: return zero value
    return llvm::ConstantInt::get(context_, llvm::APInt(64, 0));
}

llvm::Value* IRGenerator::evaluateExpr(ast::Expr* expr) {
    if (!expr) {
        return nullptr;
    }
    expr->accept(*this);
    return currentValue_;
}

llvm::Value* IRGenerator::evaluateLiteral(ast::LiteralExpr* expr) {
    std::string valueStr = expr->getValue();
    
    switch (expr->getType()) {
        case ast::LiteralExpr::LiteralType::Int: {
            int64_t value = std::stoll(valueStr);
            return llvm::ConstantInt::get(context_, llvm::APInt(64, value, true));
        }
        case ast::LiteralExpr::LiteralType::Float: {
            double value = std::stod(valueStr);
            return llvm::ConstantFP::get(context_, llvm::APFloat(value));
        }
        case ast::LiteralExpr::LiteralType::Bool: {
            bool value = (valueStr == "true");
            return llvm::ConstantInt::get(context_, llvm::APInt(1, value ? 1 : 0));
        }
        case ast::LiteralExpr::LiteralType::String: {
            // String literals need runtime allocation
            // For now, create a global string constant
            llvm::Constant* strConstant = llvm::ConstantDataArray::getString(context_, valueStr);
            llvm::GlobalVariable* globalStr = new llvm::GlobalVariable(
                *module_,
                strConstant->getType(),
                true, // isConstant
                llvm::GlobalValue::PrivateLinkage,
                strConstant,
                ".str"
            );
            return builder_->CreateBitCast(globalStr, llvm::PointerType::get(context_, 0));
        }
        case ast::LiteralExpr::LiteralType::Char: {
            uint32_t codePoint = static_cast<uint32_t>(std::stoul(valueStr));
            return llvm::ConstantInt::get(context_, llvm::APInt(32, codePoint));
        }
        case ast::LiteralExpr::LiteralType::Null:
            return llvm::ConstantPointerNull::get(llvm::PointerType::get(context_, 0));
        default:
            return nullptr;
    }
}

llvm::Value* IRGenerator::evaluateBinary(ast::BinaryExpr* expr) {
    llvm::Value* left = evaluateExpr(expr->getLeft());
    llvm::Value* right = evaluateExpr(expr->getRight());
    
    if (!left || !right) {
        return nullptr;
    }
    
    // Get types
    llvm::Type* leftType = left->getType();
    llvm::Type* rightType = right->getType();

    switch (expr->getOp()) {
        case ast::BinaryExpr::Op::Add:
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateAdd(left, right, "addtmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                // Promote to float if either operand is float
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFAdd(left, right, "addtmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                // String concatenation via runtime first_string_concat
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::FunctionType* concatType = llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false);
                llvm::Function* concatFn = module_->getFunction("first_string_concat");
                if (!concatFn)
                    concatFn = llvm::Function::Create(concatType, llvm::Function::ExternalLinkage, "first_string_concat", module_.get());
                return builder_->CreateCall(concatFn, {left, right}, "concat");
            }
            break;
        case ast::BinaryExpr::Op::Sub:
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateSub(left, right, "subtmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFSub(left, right, "subtmp");
            }
            break;
        case ast::BinaryExpr::Op::Mul:
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateMul(left, right, "multmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFMul(left, right, "multmp");
            }
            break;
        case ast::BinaryExpr::Op::Div:
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateSDiv(left, right, "divtmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFDiv(left, right, "divtmp");
            }
            break;
        case ast::BinaryExpr::Op::Eq: {
            const std::string& eqName = expr->getEqFunctionName();
            if (!eqName.empty()) {
                llvm::Function* eqFunc = module_->getFunction(eqName);
                if (eqFunc && eqFunc->getFunctionType()->getNumParams() == 2) {
                    llvm::Value* a = left;
                    llvm::Value* b = right;
                    llvm::Type* p0 = eqFunc->getFunctionType()->getParamType(0);
                    if (p0->isStructTy() && leftType->isPointerTy()) {
                        a = builder_->CreateLoad(p0, left, "loadrec");
                        b = builder_->CreateLoad(p0, right, "loadrec");
                    }
                    llvm::Value* eqResult = builder_->CreateCall(eqFunc, {a, b}, "eqtmp");
                    return eqResult;
                }
            }
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateICmpEQ(left, right, "eqtmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFCmpOEQ(left, right, "eqtmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                // String equality via runtime first_string_equals
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Type* i1 = llvm::Type::getInt1Ty(context_);
                llvm::FunctionType* eqType = llvm::FunctionType::get(i1, {i8ptr, i8ptr}, false);
                llvm::Function* eqFn = module_->getFunction("first_string_equals");
                if (!eqFn)
                    eqFn = llvm::Function::Create(eqType, llvm::Function::ExternalLinkage, "first_string_equals", module_.get());
                return builder_->CreateCall(eqFn, {left, right}, "streq");
            }
            break;
        }
        case ast::BinaryExpr::Op::Ne: {
            const std::string& eqName = expr->getEqFunctionName();
            if (!eqName.empty()) {
                llvm::Function* eqFunc = module_->getFunction(eqName);
                if (eqFunc && eqFunc->getFunctionType()->getNumParams() == 2) {
                    llvm::Value* a = left;
                    llvm::Value* b = right;
                    llvm::Type* p0 = eqFunc->getFunctionType()->getParamType(0);
                    if (p0->isStructTy() && leftType->isPointerTy()) {
                        a = builder_->CreateLoad(p0, left, "loadrec");
                        b = builder_->CreateLoad(p0, right, "loadrec");
                    }
                    llvm::Value* eqResult = builder_->CreateCall(eqFunc, {a, b}, "eqtmp");
                    return builder_->CreateNot(eqResult, "netmp");
                }
            }
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateICmpNE(left, right, "netmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFCmpONE(left, right, "netmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Type* i1 = llvm::Type::getInt1Ty(context_);
                llvm::FunctionType* eqType = llvm::FunctionType::get(i1, {i8ptr, i8ptr}, false);
                llvm::Function* eqFn = module_->getFunction("first_string_equals");
                if (!eqFn)
                    eqFn = llvm::Function::Create(eqType, llvm::Function::ExternalLinkage, "first_string_equals", module_.get());
                llvm::Value* eq = builder_->CreateCall(eqFn, {left, right}, "streq");
                return builder_->CreateNot(eq, "strne");
            }
            break;
        }
        case ast::BinaryExpr::Op::Lt: {
            const std::string& cmpName = expr->getCompareFunctionName();
            if (!cmpName.empty()) {
                llvm::Function* cmpFunc = module_->getFunction(cmpName);
                if (cmpFunc && cmpFunc->getFunctionType()->getNumParams() == 2) {
                    llvm::Value* a = left;
                    llvm::Value* b = right;
                    llvm::Type* p0 = cmpFunc->getFunctionType()->getParamType(0);
                    if (p0->isStructTy() && leftType->isPointerTy()) {
                        a = builder_->CreateLoad(p0, left, "loadrec");
                        b = builder_->CreateLoad(p0, right, "loadrec");
                    }
                    llvm::Value* cmpResult = builder_->CreateCall(cmpFunc, {a, b}, "cmp");
                    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                    if (cmpResult->getType() != i64)
                        cmpResult = builder_->CreateIntCast(cmpResult, i64, true, "cmp.i64");
                    return builder_->CreateICmpSLT(cmpResult, llvm::ConstantInt::get(i64, 0), "lttmp");
                }
            }
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateICmpSLT(left, right, "lttmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFCmpOLT(left, right, "lttmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                // String less-than via runtime first_string_compare
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                llvm::FunctionType* cmpType = llvm::FunctionType::get(i64, {i8ptr, i8ptr}, false);
                llvm::Function* cmpFn = module_->getFunction("first_string_compare");
                if (!cmpFn)
                    cmpFn = llvm::Function::Create(cmpType, llvm::Function::ExternalLinkage, "first_string_compare", module_.get());
                llvm::Value* cmpResult = builder_->CreateCall(cmpFn, {left, right}, "strcmp");
                return builder_->CreateICmpSLT(cmpResult, llvm::ConstantInt::get(i64, 0), "strlt");
            }
            break;
        }
        case ast::BinaryExpr::Op::Le: {
            const std::string& cmpName = expr->getCompareFunctionName();
            if (!cmpName.empty()) {
                llvm::Function* cmpFunc = module_->getFunction(cmpName);
                if (cmpFunc && cmpFunc->getFunctionType()->getNumParams() == 2) {
                    llvm::Value* a = left;
                    llvm::Value* b = right;
                    llvm::Type* p0 = cmpFunc->getFunctionType()->getParamType(0);
                    if (p0->isStructTy() && leftType->isPointerTy()) {
                        a = builder_->CreateLoad(p0, left, "loadrec");
                        b = builder_->CreateLoad(p0, right, "loadrec");
                    }
                    llvm::Value* cmpResult = builder_->CreateCall(cmpFunc, {a, b}, "cmp");
                    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                    if (cmpResult->getType() != i64)
                        cmpResult = builder_->CreateIntCast(cmpResult, i64, true, "cmp.i64");
                    return builder_->CreateICmpSLE(cmpResult, llvm::ConstantInt::get(i64, 0), "letmp");
                }
            }
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateICmpSLE(left, right, "letmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFCmpOLE(left, right, "letmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                // String less-than-or-equal via runtime first_string_compare
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                llvm::FunctionType* cmpType = llvm::FunctionType::get(i64, {i8ptr, i8ptr}, false);
                llvm::Function* cmpFn = module_->getFunction("first_string_compare");
                if (!cmpFn)
                    cmpFn = llvm::Function::Create(cmpType, llvm::Function::ExternalLinkage, "first_string_compare", module_.get());
                llvm::Value* cmpResult = builder_->CreateCall(cmpFn, {left, right}, "strcmp");
                return builder_->CreateICmpSLE(cmpResult, llvm::ConstantInt::get(i64, 0), "strle");
            }
            break;
        }
        case ast::BinaryExpr::Op::Gt: {
            const std::string& cmpName = expr->getCompareFunctionName();
            if (!cmpName.empty()) {
                llvm::Function* cmpFunc = module_->getFunction(cmpName);
                if (cmpFunc && cmpFunc->getFunctionType()->getNumParams() == 2) {
                    llvm::Value* a = left;
                    llvm::Value* b = right;
                    llvm::Type* p0 = cmpFunc->getFunctionType()->getParamType(0);
                    if (p0->isStructTy() && leftType->isPointerTy()) {
                        a = builder_->CreateLoad(p0, left, "loadrec");
                        b = builder_->CreateLoad(p0, right, "loadrec");
                    }
                    llvm::Value* cmpResult = builder_->CreateCall(cmpFunc, {a, b}, "cmp");
                    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                    if (cmpResult->getType() != i64)
                        cmpResult = builder_->CreateIntCast(cmpResult, i64, true, "cmp.i64");
                    return builder_->CreateICmpSGT(cmpResult, llvm::ConstantInt::get(i64, 0), "gttmp");
                }
            }
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateICmpSGT(left, right, "gttmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFCmpOGT(left, right, "gttmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                // String greater-than via runtime first_string_compare
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                llvm::FunctionType* cmpType = llvm::FunctionType::get(i64, {i8ptr, i8ptr}, false);
                llvm::Function* cmpFn = module_->getFunction("first_string_compare");
                if (!cmpFn)
                    cmpFn = llvm::Function::Create(cmpType, llvm::Function::ExternalLinkage, "first_string_compare", module_.get());
                llvm::Value* cmpResult = builder_->CreateCall(cmpFn, {left, right}, "strcmp");
                return builder_->CreateICmpSGT(cmpResult, llvm::ConstantInt::get(i64, 0), "strgt");
            }
            break;
        }
        case ast::BinaryExpr::Op::Ge: {
            const std::string& cmpName = expr->getCompareFunctionName();
            if (!cmpName.empty()) {
                llvm::Function* cmpFunc = module_->getFunction(cmpName);
                if (cmpFunc && cmpFunc->getFunctionType()->getNumParams() == 2) {
                    llvm::Value* a = left;
                    llvm::Value* b = right;
                    llvm::Type* p0 = cmpFunc->getFunctionType()->getParamType(0);
                    if (p0->isStructTy() && leftType->isPointerTy()) {
                        a = builder_->CreateLoad(p0, left, "loadrec");
                        b = builder_->CreateLoad(p0, right, "loadrec");
                    }
                    llvm::Value* cmpResult = builder_->CreateCall(cmpFunc, {a, b}, "cmp");
                    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                    if (cmpResult->getType() != i64)
                        cmpResult = builder_->CreateIntCast(cmpResult, i64, true, "cmp.i64");
                    return builder_->CreateICmpSGE(cmpResult, llvm::ConstantInt::get(i64, 0), "getmp");
                }
            }
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateICmpSGE(left, right, "getmp");
            } else if (leftType->isFloatingPointTy() || rightType->isFloatingPointTy()) {
                if (leftType->isIntegerTy()) {
                    left = builder_->CreateSIToFP(left, llvm::Type::getDoubleTy(context_));
                }
                if (rightType->isIntegerTy()) {
                    right = builder_->CreateSIToFP(right, llvm::Type::getDoubleTy(context_));
                }
                return builder_->CreateFCmpOGE(left, right, "getmp");
            } else if (leftType->isPointerTy() && rightType->isPointerTy()) {
                // String greater-than-or-equal via runtime first_string_compare
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                llvm::FunctionType* cmpType = llvm::FunctionType::get(i64, {i8ptr, i8ptr}, false);
                llvm::Function* cmpFn = module_->getFunction("first_string_compare");
                if (!cmpFn)
                    cmpFn = llvm::Function::Create(cmpType, llvm::Function::ExternalLinkage, "first_string_compare", module_.get());
                llvm::Value* cmpResult = builder_->CreateCall(cmpFn, {left, right}, "strcmp");
                return builder_->CreateICmpSGE(cmpResult, llvm::ConstantInt::get(i64, 0), "strge");
            }
            break;
        }
        case ast::BinaryExpr::Op::Mod:
            if (leftType->isIntegerTy() && rightType->isIntegerTy()) {
                return builder_->CreateSRem(left, right, "modtmp");
            } else {
                errorReporter_.error(
                    expr->getLocation(),
                    "Modulo operator only supported for integers"
                );
                return nullptr;
            }
        case ast::BinaryExpr::Op::And:
            // Logical AND - use short-circuit evaluation
            return evaluateShortCircuitAnd(expr);
        case ast::BinaryExpr::Op::Or:
            // Logical OR - use short-circuit evaluation
            return evaluateShortCircuitOr(expr);
        default:
            errorReporter_.error(
                expr->getLocation(),
                "Unsupported binary operator"
            );
            return nullptr;
    }
    
    return nullptr;
}

llvm::Value* IRGenerator::evaluateUnary(ast::UnaryExpr* expr) {
    llvm::Value* operand = evaluateExpr(expr->getOperand());
    if (!operand) {
        return nullptr;
    }
    
    switch (expr->getOp()) {
        case ast::UnaryExpr::Op::Neg:
            if (operand->getType()->isIntegerTy()) {
                return builder_->CreateNeg(operand, "negtmp");
            } else if (operand->getType()->isFloatingPointTy()) {
                return builder_->CreateFNeg(operand, "negtmp");
            }
            break;
        case ast::UnaryExpr::Op::Not:
            if (operand->getType()->isIntegerTy(1)) {
                return builder_->CreateNot(operand, "nottmp");
            } else if (operand->getType()->isIntegerTy()) {
                // Bool may be held as i64 (e.g. from a closure call that defaulted to i64).
                // Treat non-zero as true; negate by: icmp eq val, 0 → i1; then zext to i64.
                llvm::Value* asBool = builder_->CreateICmpEQ(
                    operand,
                    llvm::ConstantInt::get(operand->getType(), 0),
                    "nottmp_cmp");
                return builder_->CreateZExt(asBool, operand->getType(), "nottmp");
            }
            break;
        default:
            errorReporter_.error(
                expr->getLocation(),
                "Unsupported unary operator"
            );
            return nullptr;
    }
    
    return nullptr;
}

llvm::Value* IRGenerator::evaluateVariable(ast::VariableExpr* expr) {
    std::string name = expr->getName();
    llvm::AllocaInst* alloca = getVariable(name);

    // Check top-level `let` global variables before falling through to other lookups.
    if (!alloca) {
        auto git = globalLetVars_.find(name);
        if (git != globalLetVars_.end()) {
            llvm::Type* gletTy = git->second->getValueType();
            return builder_->CreateLoad(gletTy, git->second, name + ".glet");
        }
    }

    if (!alloca) {
        // Allow referencing a function/interaction by name as a first-class value.
        // Heap-allocate a { ptr funcptr, ptr null } closure struct so invokeClosure() works
        // and the closure survives the creating function's stack frame.
        if (llvm::Function* f = module_->getFunction(name)) {
            llvm::StructType* closureType = createStructTypeSafe(context_,
                {llvm::PointerType::get(context_, 0), llvm::PointerType::get(context_, 0)});
            const llvm::DataLayout& DL = module_->getDataLayout();
            uint64_t csz = DL.getTypeAllocSize(closureType);
            llvm::Value* closureRaw = builder_->CreateCall(
                getOrCreateFirstAlloc(),
                {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), csz)},
                name + "_closheap");
            llvm::Value* fptr = builder_->CreateBitCast(f, llvm::PointerType::get(context_, 0),
                                                        name + "_fptr");
            builder_->CreateStore(fptr,
                builder_->CreateStructGEP(closureType, closureRaw, 0, name + "_fpslot"));
            builder_->CreateStore(llvm::ConstantPointerNull::get(llvm::PointerType::get(context_, 0)),
                builder_->CreateStructGEP(closureType, closureRaw, 1, name + "_envslot"));
            return closureRaw;
        }
        // 0-arg ADT constructors (e.g. Zero, Nil, True) are parsed as VariableExpr.
        // Emit a heap-allocated tagged struct with just the discriminant tag.
        {
            auto cit = constructorIndexMap_.find(name);
            if (cit != constructorIndexMap_.end()) {
                int tagIndex = cit->second.second;
                llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
                llvm::StructType* fullType = createStructTypeSafe(context_, {tagType});
                const llvm::DataLayout& DL = module_->getDataLayout();
                uint64_t fullSize = DL.getTypeAllocSize(fullType);
                llvm::Value* rawPtr = builder_->CreateCall(
                    getOrCreateFirstAlloc(),
                    {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), fullSize)},
                    "adtheap");
                llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "adtstruct");
                builder_->CreateAlignedStore(
                    llvm::ConstantInt::get(context_, llvm::APInt(64, tagIndex)),
                    builder_->CreateStructGEP(fullType, structPtr, 0, "tagptr"),
                    llvm::Align(8));
                return builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "adtptr");
            }
        }
        errorReporter_.error(expr->getLocation(), "Undefined variable: " + name);
        return nullptr;
    }
    
    // Check if this variable has array metadata
    auto arrayIt = arrayMetadata_.find(alloca);
    if (arrayIt != arrayMetadata_.end()) {
        // Arrays are represented as pointers. When a variable stores an array pointer,
        // the alloca contains that pointer (so we must load it).
        ArrayMetadata meta = arrayIt->second;
        if (alloca->getAllocatedType()->isPointerTy()) {
            llvm::Value* loadedPtr = builder_->CreateLoad(llvm::PointerType::get(context_, 0), alloca, name + "_load");
            arrayMetadata_[loadedPtr] = meta;
            arrayMetadata_[builder_->CreateBitCast(loadedPtr, llvm::PointerType::get(context_, 0))] = meta;
            return loadedPtr;
        }
        // Fallback: treat the alloca itself as the array value (stack array).
        return builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), name + "_ptr");
    }
    
    // Check if this variable has record metadata
    auto recordIt = recordMetadata_.find(alloca);
    // Lazy registration: if alloca holds a pointer and we have no metadata, derive record type from variable decl
    if (recordIt == recordMetadata_.end() && alloca->getAllocatedType()->isPointerTy()) {
        ast::VariableDecl* vd = nullptr;
        auto itDecl = currentFunctionVarDecls_.find(name);
        if (itDecl != currentFunctionVarDecls_.end()) vd = itDecl->second;
        if (!vd && currentFunctionDecl_) vd = findVariableDeclInStatements(currentFunctionDecl_->getBody(), name);
        if (!vd && currentInteractionDecl_) vd = findVariableDeclInStatements(currentInteractionDecl_->getBody(), name);
        if (!vd && currentProgram_) {
            for (const auto& func : currentProgram_->getFunctions()) {
                vd = findVariableDeclInStatements(func->getBody(), name);
                if (vd) break;
            }
            if (!vd) {
                for (const auto& inter : currentProgram_->getInteractions()) {
                    vd = findVariableDeclInStatements(inter->getBody(), name);
                    if (vd) break;
                }
            }
        }
        if (vd && vd->getType()) {
                ast::Type* varTy = vd->getType();
                ast::RecordType* recType = nullptr;
                if (auto* rt = dynamic_cast<ast::RecordType*>(varTy)) recType = rt;
                else if (auto* gen = dynamic_cast<ast::GenericType*>(varTy)) {
                    auto tit = typeDeclsMap_.find(gen->getName());
                    if (tit != typeDeclsMap_.end() && tit->second)
                        recType = dynamic_cast<ast::RecordType*>(tit->second);
                }
                if (recType) {
                    llvm::Type* structTy = convertRecordType(recType);
                    llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
                    if (st) {
                        RecordMetadata meta;
                        meta.structType = st;
                        meta.alloca = alloca;
                        for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                        recordMetadata_[alloca] = meta;
                        llvm::Value* castPtr = builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), name + "_ptr");
                        recordMetadata_[castPtr] = meta;
                        recordIt = recordMetadata_.find(alloca);
                    }
                }
        }
    }
    if (recordIt != recordMetadata_.end()) {
        // Return the alloca cast to opaque ptr (or load if alloca holds a pointer to record).
        RecordMetadata meta = recordIt->second;
        llvm::Type* allocTy = alloca->getAllocatedType();
        if (allocTy->isPointerTy()) {
            llvm::Value* loadedPtr = builder_->CreateLoad(llvm::PointerType::get(context_, 0), alloca, name + "_load");
            // `alloca` holds a pointer to the actual record storage. When we key metadata by the loaded
            // pointer value, the canonical base pointer for field GEPs is the loaded pointer itself
            // (not the alloca that contained it).
            meta.alloca = nullptr;
            recordMetadata_[loadedPtr] = meta;
            recordMetadata_[builder_->CreateBitCast(loadedPtr, llvm::PointerType::get(context_, 0))] = meta;
            return loadedPtr;
        }
        llvm::Value* recordPtr = builder_->CreateBitCast(
            alloca,
            llvm::PointerType::get(context_, 0),
            name + "_ptr"
        );
        meta.alloca = alloca;
        recordMetadata_[recordPtr] = meta;
        return recordPtr;
    }
    
    // Load value from alloca.
    // Use tracked type if available, otherwise fall back to getAllocatedType()
    llvm::Type* loadType = nullptr;
    auto typeIt = localVarTypes_.find(name);
    if (typeIt != localVarTypes_.end()) {
        loadType = typeIt->second;
    } else {
        loadType = alloca->getAllocatedType();
    }
    if (!loadType) {
        errorReporter_.error(
            expr->getLocation(),
            "Cannot determine type for variable: " + name
        );
        return nullptr;
    }
    // Avoid DataLayout-driven alignment lookup on some LLVM builds.
    return builder_->CreateAlignedLoad(loadType, alloca, llvm::Align(8), name);
}

// Helper: extract Int literal value from an expression (LiteralExpr or BlockExpr with single literal).
// Returns true and sets out when the expr is an Int literal.
static bool getConsFirstArgLiteral(ast::Expr* e, int64_t& out) {
    if (!e) return false;
    ast::Expr* inner = e;
    if (auto* block = dynamic_cast<ast::BlockExpr*>(e)) {
        const auto& stmts = block->getStatements();
        if (stmts.size() != 1) return false;
        if (auto* exprStmt = dynamic_cast<ast::ExprStmt*>(stmts[0].get()))
            inner = exprStmt->getExpr();
    }
    auto* lit = dynamic_cast<ast::LiteralExpr*>(inner);
    if (!lit || lit->getType() != ast::LiteralExpr::LiteralType::Int) return false;
    try {
        out = std::stoll(lit->getValue());
        return true;
    } catch (...) {
        return false;
    }
}

static bool isConsCall(const std::string& funcName) {
    return funcName == "cons" || (funcName.size() > 5 && funcName.compare(funcName.size() - 4, 4, "cons") == 0 && funcName[funcName.size() - 5] == '.');
}

llvm::Value* IRGenerator::evaluateCallWithValues(const std::string& funcName,
                                                std::vector<llvm::Value*>& args,
                                                const std::vector<std::unique_ptr<ast::Type>>* inferredTypeArgs,
                                                const std::vector<std::unique_ptr<ast::Expr>>* argExprsForFallback,
                                                const SourceLocation& loc,
                                                bool tailCall) {
    static const std::vector<std::unique_ptr<ast::Type>> kEmptyInferred;
    const auto& inferred = (inferredTypeArgs && !inferredTypeArgs->empty()) ? *inferredTypeArgs : kEmptyInferred;
    const auto* argExprs = argExprsForFallback;

    // toString(x) dispatch: rewrite to type-specific function or identity (String)
    std::string name = funcName;
    if (name == "toString" && args.size() == 1) {
        if (!inferred.empty() && inferred[0]) {
            ast::Type* argType = inferred[0].get();
            if (currentTypeSubst_) {
                auto sub = substituteType(argType, *currentTypeSubst_);
                if (sub) argType = sub.get();
            }
            if (auto* prim = dynamic_cast<ast::PrimitiveType*>(argType)) {
                switch (prim->getKind()) {
                    case ast::PrimitiveType::Kind::Int:    name = "intToString"; break;
                    case ast::PrimitiveType::Kind::Float: name = "floatToString"; break;
                    case ast::PrimitiveType::Kind::Bool:  name = "boolToString"; break;
                    case ast::PrimitiveType::Kind::String: return args[0];  // identity
                    case ast::PrimitiveType::Kind::Char:  name = "charToString"; break;
                    case ast::PrimitiveType::Kind::Unit:  name = "unitToString"; break;
                    case ast::PrimitiveType::Kind::ArrayBuf: name = "arrayBufToString"; break;
                    default: break;
                }
            } else if (auto* gen = dynamic_cast<ast::GenericType*>(argType)) {
                name = "toString_" + gen->getName();
            } else if (auto* rec = dynamic_cast<ast::RecordType*>(argType)) {
                for (const auto& [typeName, declType] : typeDeclsMap_) {
                    auto* declRec = dynamic_cast<ast::RecordType*>(declType);
                    if (!declRec || declRec->getFields().size() != rec->getFields().size()) continue;
                    bool match = true;
                    for (size_t i = 0; i < rec->getFields().size(); ++i) {
                        if (rec->getFields()[i]->getName() != declRec->getFields()[i]->getName()) {
                            match = false;
                            break;
                        }
                    }
                    if (match) {
                        name = "toString_" + typeName;
                        break;
                    }
                }
            }
        }
    }

    // fmt(template, arg1, arg2, ...) dispatch: convert each arg to String then call first_fmt
    if (name == "fmt" && !args.empty()) {
        llvm::Type* ptrTy  = llvm::PointerType::get(context_, 0);
        llvm::Type* i64Ty  = llvm::Type::getInt64Ty(context_);
        llvm::Type* f64Ty  = llvm::Type::getDoubleTy(context_);

        auto getOrCreateToStr = [&](const char* cname, llvm::FunctionType* ft) -> llvm::Function* {
            if (auto* f = module_->getFunction(cname)) return f;
            return llvm::Function::Create(ft, llvm::Function::ExternalLinkage, cname, module_.get());
        };
        llvm::FunctionType* intToStrFT   = llvm::FunctionType::get(ptrTy, {i64Ty}, false);
        llvm::FunctionType* floatToStrFT = llvm::FunctionType::get(ptrTy, {f64Ty}, false);
        llvm::FunctionType* boolToStrFT  = llvm::FunctionType::get(ptrTy, {i64Ty}, false);

        // Convert args[1..] to const char*
        std::vector<llvm::Value*> strArgs;
        for (size_t i = 1; i < args.size(); ++i) {
            llvm::Value* v = args[i];
            if (!v) { strArgs.push_back(llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(ptrTy))); continue; }
            llvm::Type* ty = v->getType();
            llvm::Value* s = nullptr;
            if (ty->isPointerTy()) {
                s = v;
            } else if (ty->isIntegerTy(64)) {
                s = builder_->CreateCall(getOrCreateToStr("first_int_to_string", intToStrFT), {v}, "fmt.int");
            } else if (ty->isDoubleTy()) {
                s = builder_->CreateCall(getOrCreateToStr("first_float_to_string", floatToStrFT), {v}, "fmt.float");
            } else if (ty->isIntegerTy(1)) {
                llvm::Value* ext = builder_->CreateZExt(v, i64Ty, "fmt.b2i");
                s = builder_->CreateCall(getOrCreateToStr("first_bool_to_string", boolToStrFT), {ext}, "fmt.bool");
            } else if (ty->isIntegerTy()) {
                llvm::Value* ext = builder_->CreateSExtOrTrunc(v, i64Ty, "fmt.i2i64");
                s = builder_->CreateCall(getOrCreateToStr("first_int_to_string", intToStrFT), {ext}, "fmt.int2");
            } else {
                s = builder_->CreateBitOrPointerCast(v, ptrTy, "fmt.cast");
            }
            strArgs.push_back(s);
        }

        int64_t nArgs = static_cast<int64_t>(strArgs.size());
        llvm::Value* arrPtr;
        if (nArgs > 0) {
            llvm::ArrayType* arrTy = llvm::ArrayType::get(ptrTy, nArgs);
            llvm::AllocaInst* arr = builder_->CreateAlloca(arrTy, nullptr, "fmt.args");
            for (size_t i = 0; i < strArgs.size(); ++i) {
                std::vector<llvm::Value*> idx = {
                    llvm::ConstantInt::get(llvm::Type::getInt32Ty(context_), 0),
                    llvm::ConstantInt::get(llvm::Type::getInt32Ty(context_), static_cast<uint32_t>(i))
                };
                llvm::Value* slot = builder_->CreateGEP(arrTy, arr, idx, "fmt.slot");
                builder_->CreateStore(strArgs[i], slot);
            }
            arrPtr = builder_->CreateConstGEP2_32(arrTy, arr, 0, 0, "fmt.arr");
        } else {
            arrPtr = llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(ptrTy));
        }

        llvm::Function* fmtFn = module_->getFunction("first_fmt");
        if (!fmtFn) {
            llvm::FunctionType* ft = llvm::FunctionType::get(ptrTy, {ptrTy, i64Ty, ptrTy}, false);
            fmtFn = llvm::Function::Create(ft, llvm::Function::ExternalLinkage, "first_fmt", module_.get());
        }
        return builder_->CreateCall(fmtFn, {args[0], llvm::ConstantInt::get(i64Ty, nArgs), arrPtr}, "fmt.result");
    }

    // Propositional equality proof builtins — all proof-irrelevant, return i64 1
    if (name == "eqRefl" || name == "eqSymm" || name == "eqTrans" ||
        name == "eqSubst" || name == "eqCong") {
        return llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 1);
    }

    // Channel built-ins: handle boxing/unboxing of values
    llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
    if (name == "channel" && args.empty()) {
        llvm::Function* f = getOrCreateChannelNew(module_.get(), context_);
        return builder_->CreateCall(f, {}, "chan");
    }
    if (name == "send" && args.size() == 2) {
        llvm::Value* ch = args[0];
        llvm::Value* val = args[1];
        // Box scalar values into heap memory so we can pass as void*
        if (!val->getType()->isPointerTy()) {
            llvm::Function* allocFn = getOrCreateFirstAlloc();
            llvm::Value* size = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 8);
            llvm::Value* boxed = builder_->CreateCall(allocFn, {size}, "send.box");
            builder_->CreateAlignedStore(val, boxed, llvm::Align(8));
            val = boxed;
        }
        llvm::Function* f = getOrCreateChannelSend(module_.get(), context_);
        builder_->CreateCall(f, {ch, val});
        return llvm::ConstantPointerNull::get(llvm::PointerType::get(context_, 0));
    }
    if (name == "recv" && args.size() == 1) {
        llvm::Function* f = getOrCreateChannelRecv(module_.get(), context_);
        llvm::Value* raw = builder_->CreateCall(f, {args[0]}, "recv.raw");
        // Determine the expected element type from inferred type args
        // inferred[0] should be the channel type Channel<T>; we need T
        llvm::Type* elemTy = nullptr;
        if (!inferred.empty() && inferred[0]) {
            auto* paramType = dynamic_cast<ast::ParameterizedType*>(inferred[0].get());
            if (paramType && paramType->getBaseName() == "Channel" && !paramType->getTypeArgs().empty())
                elemTy = convertType(paramType->getTypeArgs()[0].get());
        }
        if (elemTy && !elemTy->isPointerTy() && !elemTy->isVoidTy()) {
            // Unbox: load scalar from void*
            return builder_->CreateAlignedLoad(elemTy, raw, llvm::Align(8), "recv.val");
        }
        return raw; // pointer types pass through
    }

    // Call via closure when the name is a local variable (e.g. parameter f in optionMap body)
    llvm::AllocaInst* calleeAlloca = getVariable(name);
    if (calleeAlloca && calleeAlloca->getAllocatedType()->isPointerTy()) {
        llvm::Value* closure = builder_->CreateLoad(calleeAlloca->getAllocatedType(), calleeAlloca, name + ".load");
        // Determine the closure's return type from the AST type of the variable.
        // Previously this was hard-coded to i64, which breaks when calling closures
        // that return non-i64 values (e.g. Option<T> represented as ptr).
        llvm::Type* retTy = nullptr;
        auto getVarAstType = [&](const std::string& var) -> ast::Type* {
            // Check local variable declarations first (covers let bindings)
            auto itDecl = currentFunctionVarDecls_.find(var);
            if (itDecl != currentFunctionVarDecls_.end() && itDecl->second)
                return itDecl->second->getType();
            if (currentFunctionDecl_) {
                for (const auto& p : currentFunctionDecl_->getParameters()) {
                    if (p && p->getName() == var) return p->getType();
                }
            }
            if (currentInteractionDecl_) {
                for (const auto& p : currentInteractionDecl_->getParameters()) {
                    if (p && p->getName() == var) return p->getType();
                }
            }
            return nullptr;
        };
        ast::Type* varAstType = getVarAstType(name);
        std::unique_ptr<ast::Type> varAstTypeSubstituted;
        if (varAstType) {
            if (currentTypeSubst_) {
                varAstTypeSubstituted = substituteType(varAstType, *currentTypeSubst_);
                if (varAstTypeSubstituted) varAstType = varAstTypeSubstituted.get();
            }
            if (auto* fty = dynamic_cast<ast::FunctionType*>(varAstType)) {
                if (fty->getReturnType()) {
                    retTy = convertType(fty->getReturnType());
                } else {
                    retTy = llvm::Type::getVoidTy(context_);
                }
            }
        }
        // For let-bound lambdas without an explicit type annotation on the VarDecl,
        // fall back to the lambda expression's own return type annotation.
        if (!retTy) {
            auto itDecl = currentFunctionVarDecls_.find(name);
            if (itDecl != currentFunctionVarDecls_.end() && itDecl->second) {
                if (auto* lambda = dynamic_cast<ast::LambdaExpr*>(itDecl->second->getInitializer())) {
                    if (ast::Type* lambdaRet = lambda->getReturnType()) {
                        retTy = convertType(lambdaRet);
                    }
                }
            }
        }
        if (!retTy) {
            // Try the enclosing function's return type — in a monomorphized body the
            // closure we are calling almost always returns the same type as the outer fn.
            if (currentFunction_) {
                llvm::Type* fnRet = currentFunction_->getReturnType();
                if (fnRet && !fnRet->isVoidTy())
                    retTy = fnRet;
            }
            if (!retTy)
                retTy = llvm::Type::getInt64Ty(context_);
        }
        llvm::Value* result = invokeClosure(closure, args, retTy);
        if (!result && retTy->isVoidTy()) {
            // Expression position expects a value; use i64 0 for Unit/void.
            return llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
        }
        return result;
    }

    // Look up function in module
    llvm::Function* func = module_->getFunction(name);

    // Call monomorphized generic when we have inferred type args or can infer from context
    ast::FunctionDecl* astFunc = nullptr;
    size_t inferredCount = inferred.size();
    if (currentProgram_) {
        ast::FunctionDecl* firstMatch = nullptr;
        for (const auto& f : currentProgram_->getFunctions()) {
            if (f && f->getName() == name) {
                // Prefer the overload whose generic param count matches inferred type args.
                size_t gp = f->getGenericParams().size();
                bool sizeMatch = (inferredCount == 0 || gp == inferredCount);
                if (!firstMatch && (f->isSignature() || !firstMatch)) firstMatch = f.get();
                if (sizeMatch) {
                    if (!astFunc || (astFunc->isSignature() && !f->isSignature()))
                        astFunc = f.get();
                    if (!astFunc->isSignature()) break;
                } else if (!astFunc) {
                    astFunc = f.get();
                } else if (astFunc->isSignature() && !f->isSignature()) {
                    astFunc = f.get();
                }
            }
        }
    }
    // Imported generic (e.g. optionMap, some from Prelude): resolve from loaded modules to monomorphize
    if (!astFunc && moduleResolver_) {
        for (const std::string& modName : moduleResolver_->getLoadedModuleNames()) {
            if (inferredCount > 0) {
                // Pick the overload whose generic param count matches the inferred type args.
                auto allOverloads = moduleResolver_->getAllFunctions(modName, name);
                for (auto* f : allOverloads) {
                    if (f && f->getGenericParams().size() == inferredCount) {
                        astFunc = f;
                        break;
                    }
                }
                if (astFunc) break;
            }
            if (!astFunc) {
                astFunc = moduleResolver_->getFunction(modName, name);
                if (astFunc) break;
            }
        }
    }
    if (astFunc && !astFunc->getGenericParams().empty()) {
            std::vector<ast::Type*> typeArgs;
            std::vector<std::unique_ptr<ast::Type>> typeArgsStorage;
            if (!inferred.empty()) {
                if (currentTypeSubst_) {
                    for (const auto& t : inferred) {
                        if (!t) continue;
                        auto sub = substituteType(t.get(), *currentTypeSubst_);
                        if (sub) {
                            typeArgsStorage.push_back(std::move(sub));
                            typeArgs.push_back(typeArgsStorage.back().get());
                        } else {
                            typeArgs.push_back(t.get());
                        }
                    }
                } else {
                    for (const auto& t : inferred)
                        if (t) typeArgs.push_back(t.get());
                }
            } else if (currentTypeSubst_) {
                for (const auto& gp : astFunc->getGenericParams()) {
                    auto it = currentTypeSubst_->find(gp.name);
                    if (it == currentTypeSubst_->end() || !it->second) break;
                    typeArgs.push_back(it->second);
                }
                // In monomorphized body, infer type for no-arg generics (e.g. none()) from current function return type
                size_t noArgNonErased = 0;
                for (const auto& gp : astFunc->getGenericParams())
                    if (!gp.isUniv() && gp.kind != ast::GenericParamKind::PropSort) noArgNonErased++;
                if (typeArgs.empty() && noArgNonErased == 1 && currentFunctionDecl_ &&
                    currentFunctionDecl_->getReturnType()) {
                    std::unique_ptr<ast::Type> subRet = substituteType(currentFunctionDecl_->getReturnType(), *currentTypeSubst_);
                    if (subRet) {
                        if (auto* p = dynamic_cast<ast::ParameterizedType*>(subRet.get()))
                            if (p->getTypeArgs().size() == 1 && p->getTypeArgs()[0]) {
                                std::unique_ptr<ast::Type> elemCopy = copyType(p->getTypeArgs()[0].get());
                                if (elemCopy) {
                                    typeArgsStorage.push_back(std::move(elemCopy));
                                    typeArgs.push_back(typeArgsStorage.back().get());
                                }
                            }
                    }
                }
            } else if (argExprs && argExprs->size() == astFunc->getParameters().size()) {
                auto getDeclBody = [this]() -> const std::vector<std::unique_ptr<ast::Stmt>>* {
                    if (currentFunctionDecl_) return &currentFunctionDecl_->getBody();
                    if (currentInteractionDecl_) return &currentInteractionDecl_->getBody();
                    return nullptr;
                };
                const auto* body = getDeclBody();
                if (body) {
                    std::map<std::string, ast::Type*> subst;
                    for (size_t i = 0; i < argExprs->size(); ++i) {
                        ast::Type* paramType = astFunc->getParameters()[i]->getType();
                        ast::Type* argType = nullptr;
                        if (auto* varExpr = dynamic_cast<ast::VariableExpr*>((*argExprs)[i].get())) {
                            for (const auto& stmt : *body) {
                                if (auto* vd = dynamic_cast<ast::VariableDecl*>(stmt.get())) {
                                    if (vd->getName() == varExpr->getName() && vd->getType()) {
                                        argType = vd->getType();
                                        break;
                                    }
                                }
                            }
                        }
                        if (!argType) continue;
                        auto* pParam = dynamic_cast<ast::ParameterizedType*>(paramType);
                        auto* pArg = dynamic_cast<ast::ParameterizedType*>(argType);
                        if (pParam && pArg) {
                            bool sameBase = pParam->getBaseName() == pArg->getBaseName();
                            bool crossArrVec = !sameBase &&
                                ((pParam->getBaseName() == "Array" || pParam->getBaseName() == "Vec") &&
                                 (pArg->getBaseName() == "Array" || pArg->getBaseName() == "Vec"));
                            if (sameBase && pParam->getTypeArgs().size() == pArg->getTypeArgs().size()) {
                                for (size_t j = 0; j < pParam->getTypeArgs().size(); ++j) {
                                    if (auto* g = dynamic_cast<ast::GenericType*>(pParam->getTypeArgs()[j].get())) {
                                        // Nat vars are encoded as "$nat_var:m"; use plain name for subst key.
                                        std::string key = g->getName();
                                        if (key.rfind("$nat_var:", 0) == 0) key = key.substr(9);
                                        if (pArg->getTypeArgs()[j]) subst[key] = pArg->getTypeArgs()[j].get();
                                    }
                                }
                            } else if (crossArrVec && !pParam->getTypeArgs().empty() && !pArg->getTypeArgs().empty()) {
                                // Array<T> vs Vec<T, n>: match element type at position 0
                                if (auto* g = dynamic_cast<ast::GenericType*>(pParam->getTypeArgs()[0].get())) {
                                    if (pArg->getTypeArgs()[0]) subst[g->getName()] = pArg->getTypeArgs()[0].get();
                                }
                            }
                        } else if (auto* gParam = dynamic_cast<ast::GenericType*>(paramType)) {
                            subst[gParam->getName()] = argType;
                        }
                    }
                    size_t nonErasedGP = 0;
                    for (const auto& gp : astFunc->getGenericParams())
                        if (!gp.isUniv() && gp.kind != ast::GenericParamKind::PropSort) nonErasedGP++;
                    if (subst.size() == nonErasedGP) {
                        for (const auto& gp : astFunc->getGenericParams()) {
                            if (gp.isUniv() || gp.kind == ast::GenericParamKind::PropSort) continue;
                            auto it = subst.find(gp.name);
                            if (it == subst.end() || !it->second) break;
                            typeArgs.push_back(it->second);
                        }
                    }
                }
            }
            size_t nonErasedGP = 0;
            for (const auto& gp : astFunc->getGenericParams())
                if (!gp.isUniv() && gp.kind != ast::GenericParamKind::PropSort) nonErasedGP++;
            // Nat type args ($nat:N, $nat_expr:...) are runtime-erased; exclude from size check.
            size_t natArgCount = 0;
            for (ast::Type* ta : typeArgs)
                if (auto* g = dynamic_cast<ast::GenericType*>(ta))
                    if (g->getName().rfind("$nat", 0) == 0) natArgCount++;
            if (typeArgs.size() - natArgCount == nonErasedGP - natArgCount) {
                bool allConcrete = true;
                for (ast::Type* ta : typeArgs) {
                    if (ta && dynamic_cast<ast::GenericType*>(ta)) {
                        const std::string& n = static_cast<ast::GenericType*>(ta)->getName();
                        // $nat:N and $nat_expr:... are concrete nat values — treat as concrete.
                        if (n.rfind("$nat", 0) != 0) {
                            allConcrete = false;
                            break;
                        }
                    }
                }
                if (allConcrete) {
                    llvm::Function* monoFunc = monomorphizeFunction(astFunc, typeArgs);
                    if (monoFunc) {
                        bool needBody = monoFunc->isDeclaration() && generatingMonomorphized_.count(monoFunc) == 0;
                        if (needBody)
                            generateMonomorphizedBody(astFunc, typeArgs, monoFunc);
                        func = monoFunc;
                    }
                }
            }
    }

    auto i8ptr = llvm::PointerType::get(context_, 0);
    auto i32 = llvm::Type::getInt32Ty(context_);
    auto i64 = llvm::Type::getInt64Ty(context_);
    auto f64 = llvm::Type::getDoubleTy(context_);
    auto voidTy = llvm::Type::getVoidTy(context_);

    // Stdlib (Phase 7.3): map First name -> C symbol and signature when not in module
    auto getStdlibSig = [&](const std::string& n) -> std::pair<std::string, llvm::FunctionType*> {
        if (n == "toInt") return {"first_char_to_int", llvm::FunctionType::get(i64, {i32}, false)};
        if (n == "fromInt") return {"first_char_from_int", llvm::FunctionType::get(i32, {i64}, false)};
        if (n == "charToString") return {"first_char_to_string", llvm::FunctionType::get(i8ptr, {i32}, false)};
        if (n == "succ") return {"first_char_succ", llvm::FunctionType::get(i32, {i32}, false)};
        if (n == "pred") return {"first_char_pred", llvm::FunctionType::get(i32, {i32}, false)};
        if (n == "category") return {"first_char_category", llvm::FunctionType::get(i8ptr, {i32}, false)};
        if (n == "isAlpha") return {"first_char_is_alpha", llvm::FunctionType::get(i64, {i32}, false)};
        if (n == "isDigit") return {"first_char_is_digit", llvm::FunctionType::get(i64, {i32}, false)};
        if (n == "isWhitespace") return {"first_char_is_whitespace", llvm::FunctionType::get(i64, {i32}, false)};
        if (n == "isUpper") return {"first_char_is_upper", llvm::FunctionType::get(i64, {i32}, false)};
        if (n == "isLower") return {"first_char_is_lower", llvm::FunctionType::get(i64, {i32}, false)};
        if (n == "print" || n == "println")
            return {n, llvm::FunctionType::get(voidTy, {i8ptr}, false)};
        if (n == "sleep")
            return {"first_sleep", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "readLine")
            return {"readLine", llvm::FunctionType::get(i8ptr, false)};
        if (n == "readFile")
            return {"readFile", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "writeFile")
            return {"writeFile", llvm::FunctionType::get(voidTy, {i8ptr, i8ptr}, false)};
        if (n == "sin" || n == "cos" || n == "sqrt" || n == "abs" || n == "floor" || n == "ceil" || n == "tan" || n == "exp" || n == "log" || n == "log10" || n == "round" || n == "sign")
            return {"first_" + n, llvm::FunctionType::get(f64, {f64}, false)};
        if (n == "pow")
            return {"first_pow", llvm::FunctionType::get(f64, {f64, f64}, false)};
        if (n == "min" || n == "max")
            return {"first_" + n, llvm::FunctionType::get(f64, {f64, f64}, false)};
        if (n == "minInt") return {"first_min_int", llvm::FunctionType::get(i64, {i64, i64}, false)};
        if (n == "maxInt") return {"first_max_int", llvm::FunctionType::get(i64, {i64, i64}, false)};
        if (n == "pi" || n == "e")
            return {"first_" + n, llvm::FunctionType::get(f64, false)};
        // Date (opaque Int handle)
        if (n == "now") return {"first_date_now", llvm::FunctionType::get(i64, false)};
        if (n == "format") return {"first_date_format", llvm::FunctionType::get(i8ptr, {i64, i8ptr}, false)};
        if (n == "parse") return {"first_date_parse", llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "getYear") return {"first_date_get_year", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "getMonth") return {"first_date_get_month", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "getDay") return {"first_date_get_day", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "getHours") return {"first_date_get_hours", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "getMinutes") return {"first_date_get_minutes", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "getSeconds") return {"first_date_get_seconds", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "addSeconds") return {"first_date_add_seconds", llvm::FunctionType::get(i64, {i64, i64}, false)};
        // ArrayBuf and binary I/O
        if (n == "arrayBufCreate") return {"first_arraybuf_alloc", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "arrayBufLength") return {"first_arraybuf_length", llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "arrayBufGet") return {"first_arraybuf_get", llvm::FunctionType::get(i64, {i8ptr, i64}, false)};
        if (n == "arrayBufSet") return {"first_arraybuf_set", llvm::FunctionType::get(voidTy, {i8ptr, i64, i64}, false)};
        if (n == "readFileBytes") return {"first_read_file_bytes", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "writeFileBytes") return {"first_write_file_bytes", llvm::FunctionType::get(voidTy, {i8ptr, i8ptr}, false)};
        if (n == "base64Encode") return {"first_base64_encode", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "base64Decode") return {"first_base64_decode", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "arrayBufToString") return {"first_arraybuf_to_string", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strEquals") return {"first_string_equals", llvm::FunctionType::get(llvm::Type::getInt1Ty(context_), {i8ptr, i8ptr}, false)};
        if (n == "strCompare") return {"first_string_compare", llvm::FunctionType::get(i64, {i8ptr, i8ptr}, false)};
        if (n == "strLength") return {"first_string_length", llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "strConcat") return {"first_string_concat", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false)};
        if (n == "strSlice") return {"first_string_slice", llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64}, false)};
        if (n == "strToInt") return {"first_string_to_int", llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "strToFloat") return {"first_string_to_float", llvm::FunctionType::get(f64, {i8ptr}, false)};
        if (n == "intToString") return {"first_int_to_string", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "floatToString") return {"first_float_to_string", llvm::FunctionType::get(i8ptr, {f64}, false)};
        if (n == "boolToString") return {"first_bool_to_string", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "floatToInt") return {"first_float_to_int", llvm::FunctionType::get(i64, {f64}, false)};
        if (n == "intToFloat") return {"first_int_to_float", llvm::FunctionType::get(f64, {i64}, false)};
        if (n == "unitToString") return {"first_unit_to_string", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "strCharAt") return {"first_string_char_at", llvm::FunctionType::get(i64, {i8ptr, i64}, false)};
        if (n == "strCodePointAt") return {"first_string_code_point_at", llvm::FunctionType::get(i64, {i8ptr, i64}, false)};
        if (n == "strFromCharCode") return {"first_string_from_char_code", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "sha256") return {"first_sha256", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "base64EncodeStr") return {"first_base64_encode_str", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "base64DecodeStr") return {"first_base64_decode_str", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strIndexOf") return {"first_string_index_of", llvm::FunctionType::get(i64, {i8ptr, i8ptr, i64}, false)};
        if (n == "strLastIndexOf") return {"first_string_last_index_of", llvm::FunctionType::get(i64, {i8ptr, i8ptr, i64}, false)};
        if (n == "strIncludes") return {"first_string_includes", llvm::FunctionType::get(i64, {i8ptr, i8ptr, i64}, false)};
        if (n == "strStartsWith") return {"first_string_starts_with", llvm::FunctionType::get(i64, {i8ptr, i8ptr, i64}, false)};
        if (n == "strEndsWith") return {"first_string_ends_with", llvm::FunctionType::get(i64, {i8ptr, i8ptr, i64}, false)};
        if (n == "strToLower") return {"first_string_to_lower", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strToUpper") return {"first_string_to_upper", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strTrim") return {"first_string_trim", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strTrimStart") return {"first_string_trim_start", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strTrimEnd") return {"first_string_trim_end", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strPadStart") return {"first_string_pad_start", llvm::FunctionType::get(i8ptr, {i8ptr, i64, i8ptr}, false)};
        if (n == "strPadEnd") return {"first_string_pad_end", llvm::FunctionType::get(i8ptr, {i8ptr, i64, i8ptr}, false)};
        if (n == "strRepeat") return {"first_string_repeat", llvm::FunctionType::get(i8ptr, {i8ptr, i64}, false)};
        if (n == "strNormalize") return {"first_string_normalize", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false)};
        // New string built-ins
        if (n == "strSplit") return {"first_string_split", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false)};
        if (n == "strLines") return {"first_string_lines", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "strReplace") return {"first_string_replace", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr, i8ptr}, false)};
        if (n == "strReplaceAll") return {"first_string_replace_all", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr, i8ptr}, false)};
        if (n == "strJoin") return {"first_string_join", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false)};
        // New array built-ins (arrayTake/arrayDrop handled before getStdlibSig with elem_size)
        if (n == "arrayTake") return {"first_array_take", llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64}, false)};
        if (n == "arrayDrop") return {"first_array_drop", llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64}, false)};
        // Stdio
        if (n == "readInt") return {"first_read_int", llvm::FunctionType::get(i64, {}, false)};
        if (n == "readFloat") return {"first_read_float", llvm::FunctionType::get(f64, {}, false)};
        if (n == "eprintln") return {"first_eprintln", llvm::FunctionType::get(voidTy, {i8ptr}, false)};
        // Interaction<T> deferred constructors
        if (n == "pureInteraction")    return {"first_interaction_pure",     llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "printlnInteraction") return {"first_interaction_println",  llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "printInteraction")   return {"first_interaction_print",    llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "readLineInteraction")  return {"first_interaction_readline",  llvm::FunctionType::get(i8ptr, {}, false)};
        if (n == "readFileInteraction")  return {"first_interaction_readfile",  llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "writeFileInteraction") return {"first_interaction_writefile", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false)};
        if (n == "eprintlnInteraction")  return {"first_interaction_eprintln",  llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "sleepInteraction")     return {"first_interaction_sleep",     llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "noOpInteraction")      return {"noOpInteraction",             llvm::FunctionType::get(i8ptr, {}, false)};
        // runInteraction(m) — executes deferred computation; returns opaque ptr (the T value)
        if (n == "runInteraction") return {"first_run_interaction", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        // IO
        if (n == "appendFile") return {"first_append_file", llvm::FunctionType::get(voidTy, {i8ptr, i8ptr}, false)};
        if (n == "fileExists") return {"first_file_exists", llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "deleteFile") return {"first_delete_file", llvm::FunctionType::get(voidTy, {i8ptr}, false)};
        if (n == "listDir") return {"first_list_dir", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        // OS
        if (n == "getArgs") return {"first_get_args", llvm::FunctionType::get(i8ptr, {}, false)};
        if (n == "getEnv") return {"first_get_env", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "exitProgram") return {"first_exit", llvm::FunctionType::get(voidTy, {i64}, false)};
        // Path module (bodyless export function pattern)
        if (n == "basename")   return {"first_path_basename",  llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "dirname")    return {"first_path_dirname",   llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "extension")  return {"first_path_extension", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "stem")       return {"first_path_stem",      llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "isAbsolute") return {"first_path_is_absolute", llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "join")       return {"first_path_join",      llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "normalize")  return {"first_path_normalize", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "socketConnect") return {"first_socket_connect", llvm::FunctionType::get(i64, {i8ptr, i64}, false)};
        if (n == "socketSend") return {"first_socket_send", llvm::FunctionType::get(i64, {i64, i8ptr}, false)};
        if (n == "socketRecv") return {"first_socket_recv_str", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "socketClose") return {"first_socket_close", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "httpGet") return {"first_http_get", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "httpPost") return {"first_http_post", llvm::FunctionType::get(i8ptr, {i8ptr, i8ptr}, false)};
        if (n == "httpRequest") return {"first_http_request", llvm::FunctionType::get(i64, {i8ptr, i8ptr, i8ptr, i8ptr, i8ptr, i8ptr}, false)};
        if (n == "httpServerCreate") return {"first_http_server_create", llvm::FunctionType::get(i64, {i8ptr, i64}, false)};
        if (n == "httpServerGet") return {"first_http_server_get", llvm::FunctionType::get(voidTy, {i64, i8ptr, i64}, false)};
        if (n == "httpServerPost") return {"first_http_server_post", llvm::FunctionType::get(voidTy, {i64, i8ptr, i64}, false)};
        if (n == "httpServerListen") return {"first_http_server_listen", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "httpServerClose") return {"first_http_server_close", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "httpReqMethod") return {"first_http_req_method", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqPath") return {"first_http_req_path", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqParamsJson") return {"first_http_req_params_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqQueryJson") return {"first_http_req_query_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqHeadersJson") return {"first_http_req_headers_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqBody") return {"first_http_req_body", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpResponseCreate") return {"first_http_response_create", llvm::FunctionType::get(i64, {i64, i8ptr, i8ptr}, false)};
        if (n == "httpRespStatus") return {"first_http_resp_status", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "httpRespHeadersJson") return {"first_http_resp_headers_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpRespBody") return {"first_http_resp_body", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "jsonPrettify") return {"first_json_prettify", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "jsonStringifyString") return {"first_json_stringify_string", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        if (n == "jsonStringifyInt") return {"first_json_stringify_int", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "jsonStringifyFloat") return {"first_json_stringify_float", llvm::FunctionType::get(i8ptr, {f64}, false)};
        // JSON node built-ins
        if (n == "jsonBuiltinNull")    return {"jsonBuiltinNull",    llvm::FunctionType::get(i64, {}, false)};
        if (n == "jsonBuiltinBool")    return {"jsonBuiltinBool",    llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinNum")     return {"jsonBuiltinNum",     llvm::FunctionType::get(i64, {f64}, false)};
        if (n == "jsonBuiltinStr")     return {"jsonBuiltinStr",     llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "jsonBuiltinParse")   return {"jsonBuiltinParse",   llvm::FunctionType::get(i64, {i8ptr}, false)};
        if (n == "jsonBuiltinIsNull")  return {"jsonBuiltinIsNull",  llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinIsBool")  return {"jsonBuiltinIsBool",  llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinIsNum")   return {"jsonBuiltinIsNum",   llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinIsStr")   return {"jsonBuiltinIsStr",   llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinIsArray") return {"jsonBuiltinIsArray", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinIsObject")return {"jsonBuiltinIsObject",llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinGetBool") return {"jsonBuiltinGetBool", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "jsonBuiltinGetNum")  return {"jsonBuiltinGetNum",  llvm::FunctionType::get(f64, {i64}, false)};
        if (n == "jsonBuiltinGetStr")  return {"jsonBuiltinGetStr",  llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "jsonBuiltinGetField")return {"jsonBuiltinGetField",llvm::FunctionType::get(i64, {i64, i8ptr}, false)};
        if (n == "jsonBuiltinGetArray")return {"jsonBuiltinGetArray",llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "jsonBuiltinGetKeys") return {"jsonBuiltinGetKeys", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "jsonBuiltinToJson")  return {"jsonBuiltinToJson",  llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "jsonBuiltinFormatJson") return {"jsonBuiltinFormatJson", llvm::FunctionType::get(i8ptr, {i64}, false)};
        // HashMap built-ins
        // HashMap: dispatch handled in evaluateCallWithValues based on K type (inferred[0])
        // These string-key fallbacks are used when K is unknown/unset
        if (n == "hashmapNew")     return {"first_hashmap_new",      llvm::FunctionType::get(i64, {}, false)};
        if (n == "hashmapInsert")  return {"first_hashmap_insert",   llvm::FunctionType::get(voidTy, {i64, i8ptr, i64}, false)};
        if (n == "hashmapGet")     return {"first_hashmap_get",      llvm::FunctionType::get(i64, {i64, i8ptr}, false)};
        if (n == "hashmapContains")return {"first_hashmap_contains", llvm::FunctionType::get(i64, {i64, i8ptr}, false)};
        if (n == "hashmapRemove")  return {"first_hashmap_remove",   llvm::FunctionType::get(voidTy, {i64, i8ptr}, false)};
        if (n == "hashmapSize")    return {"first_hashmap_size",     llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "hashmapKeys")    return {"first_hashmap_keys",     llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "hashmapValues")  return {"first_hashmap_values",   llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "hashmapFree")    return {"first_hashmap_free",     llvm::FunctionType::get(voidTy, {i64}, false)};
        // HashMap user-visible names (HashMap.first module signatures)
        if (n == "newMap")     return {"first_hashmap_new",      llvm::FunctionType::get(i64, {}, false)};
        if (n == "mapInsert")  return {"first_hashmap_insert",   llvm::FunctionType::get(voidTy, {i64, i8ptr, i64}, false)};
        if (n == "mapGet")     return {"first_hashmap_get",      llvm::FunctionType::get(i64, {i64, i8ptr}, false)};
        if (n == "mapContains")return {"first_hashmap_contains", llvm::FunctionType::get(i64, {i64, i8ptr}, false)};
        if (n == "mapRemove")  return {"first_hashmap_remove",   llvm::FunctionType::get(voidTy, {i64, i8ptr}, false)};
        if (n == "mapSize")    return {"first_hashmap_size",     llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "mapKeys")    return {"first_hashmap_keys",     llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "mapValues")  return {"first_hashmap_values",   llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "mapFree")    return {"first_hashmap_free",     llvm::FunctionType::get(voidTy, {i64}, false)};
        // JSON escape (returns String)
        if (n == "jsonBuiltinEscape") return {"jsonBuiltinEscape", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        // Channel operations
        if (n == "channel") return {"first_channel_new", llvm::FunctionType::get(i8ptr, {}, false)};
        if (n == "send")    return {"first_channel_send", llvm::FunctionType::get(voidTy, {i8ptr, i8ptr}, false)};
        if (n == "recv")    return {"first_channel_recv", llvm::FunctionType::get(i8ptr, {i8ptr}, false)};
        // HTTP client built-ins
        if (n == "httpRequest") return {"first_http_request", llvm::FunctionType::get(i64, {i8ptr,i8ptr,i8ptr,i8ptr,i8ptr,i8ptr}, false)};
        if (n == "httpRespStatus") return {"first_http_resp_status", llvm::FunctionType::get(i64, {i64}, false)};
        if (n == "httpRespBody") return {"first_http_resp_body", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpRespHeadersJson") return {"first_http_resp_headers_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        // HTTP server built-ins
        if (n == "httpServerCreate") return {"first_http_server_create", llvm::FunctionType::get(i64, {i8ptr,i64}, false)};
        if (n == "httpServerGet") return {"first_http_server_get", llvm::FunctionType::get(voidTy, {i64,i8ptr,i64}, false)};
        if (n == "httpServerPost") return {"first_http_server_post", llvm::FunctionType::get(voidTy, {i64,i8ptr,i64}, false)};
        if (n == "httpServerListen") return {"first_http_server_listen", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "httpServerClose") return {"first_http_server_close", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "httpReqMethod") return {"first_http_req_method", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqPath") return {"first_http_req_path", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqBody") return {"first_http_req_body", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqHeadersJson") return {"first_http_req_headers_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "httpReqParamsJson") return {"first_http_req_params_json", llvm::FunctionType::get(i8ptr, {i64}, false)};
        // TCP socket built-ins
        if (n == "tcpConnect") return {"first_socket_connect", llvm::FunctionType::get(i64, {i8ptr,i64}, false)};
        if (n == "tcpSend") return {"first_socket_send", llvm::FunctionType::get(i64, {i64,i8ptr}, false)};
        if (n == "tcpRecv") return {"first_socket_recv_str", llvm::FunctionType::get(i8ptr, {i64}, false)};
        if (n == "tcpClose") return {"first_socket_close", llvm::FunctionType::get(voidTy, {i64}, false)};
        if (n == "tcpListen") return {"first_socket_listen", llvm::FunctionType::get(i64, {i8ptr,i64}, false)};
        if (n == "tcpAccept") return {"first_socket_accept", llvm::FunctionType::get(i64, {i64}, false)};
        return {"", nullptr};
    };

    // Phase 2: user-defined effect op dispatch via first_effect_dispatch.
    // Only route through the handler stack when:
    //   (a) this op is a user-declared effect operation, AND
    //   (b) the enclosing interaction declares a row that contains the owning effect.
    // Without check (b), ANY interaction calling e.g. the built-in `println` would be
    // routed to the handler stack if a user effect happens to declare an op also named
    // `println`, causing a spurious "called outside withHandler context" abort (Bug #11).
    auto opOwnerInRow = [&](const std::string& opName) -> bool {
        if (!currentInteractionDecl_ || !currentInteractionDecl_->hasEffectRow())
            return false;
        const auto& row = currentInteractionDecl_->getEffectRow();
        for (const auto& [effName, ops] : effectDecls_) {
            for (const auto& op : ops) {
                if (op == opName) {
                    // Check whether this effect is in the interaction's row annotation.
                    for (const auto& r : row)
                        if (r == effName) return true;
                }
            }
        }
        return false;
    };
    if (!userEffectOps_.empty() && userEffectOps_.count(name) && opOwnerInRow(name)) {
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
        llvm::Type* i32Ty = llvm::Type::getInt32Ty(context_);
        // Create global string constant for op name
        llvm::Constant* opNameConst = llvm::ConstantDataArray::getString(context_, name);
        llvm::GlobalVariable* opNameGv = new llvm::GlobalVariable(
            *module_, opNameConst->getType(), /*isConst=*/true,
            llvm::GlobalValue::PrivateLinkage, opNameConst, ".effop." + name);
        opNameGv->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
        llvm::Value* opNamePtr = builder_->CreateBitCast(opNameGv, ptrTy, "effop.name");
        int32_t numArgs = static_cast<int32_t>(args.size());
        llvm::Value* arg0 = numArgs >= 1 && args[0] ? args[0] : llvm::ConstantPointerNull::get(llvm::PointerType::get(context_, 0));
        llvm::Value* arg1 = numArgs >= 2 && args[1] ? args[1] : llvm::ConstantPointerNull::get(llvm::PointerType::get(context_, 0));
        // Bitcast args to ptr for the ABI
        if (arg0->getType() != ptrTy) arg0 = builder_->CreateIntToPtr(arg0, ptrTy, "effarg0");
        if (arg1->getType() != ptrTy) arg1 = builder_->CreateIntToPtr(arg1, ptrTy, "effarg1");
        llvm::FunctionType* dispFTy = llvm::FunctionType::get(ptrTy, {ptrTy, i32Ty, ptrTy, ptrTy}, false);
        llvm::Function* dispFn = module_->getFunction("first_effect_dispatch");
        if (!dispFn)
            dispFn = llvm::Function::Create(dispFTy, llvm::Function::ExternalLinkage,
                                             "first_effect_dispatch", module_.get());
        llvm::Value* numArgsVal = llvm::ConstantInt::get(i32Ty, numArgs);
        return builder_->CreateCall(dispFn, {opNamePtr, numArgsVal, arg0, arg1}, "effdisp");
    }

    if (!func) {
        // Check stdlib C symbol mapping first so Date/Math functions resolve to their
        // C runtime names (e.g. "format" -> "first_date_format") before the astFunc
        // path creates an extern with the original First name and blocks this lookup.
        auto [cSymbol, funcType] = getStdlibSig(name);
        if (funcType) {
            func = module_->getFunction(cSymbol);
            if (!func)
                func = llvm::Function::Create(funcType, llvm::Function::ExternalLinkage, cSymbol, module_.get());
        } else if (astFunc && astFunc->getGenericParams().empty()) {
            // User-defined or imported non-generic function: forward-declare from AST to avoid
            // a mismatched default i64 signature that leaves call sites with <badref>.
            std::vector<llvm::Type*> paramTypes;
            for (const auto& p : astFunc->getParameters()) {
                llvm::Type* pt = p ? convertType(p->getType()) : nullptr;
                paramTypes.push_back(pt ? pt : i64);
            }
            llvm::Type* retTy = convertType(astFunc->getReturnType());
            if (!retTy) retTy = i64;
            llvm::FunctionType* ft = llvm::FunctionType::get(retTy, paramTypes, false);
            func = module_->getFunction(name);
            if (!func) {
                func = llvm::Function::Create(ft, llvm::Function::ExternalLinkage, name, module_.get());
            }
        } else {
            std::vector<llvm::Type*> paramTypes;
            for (auto* v : args) paramTypes.push_back(v ? v->getType() : i64);
            llvm::FunctionType* defaultType = llvm::FunctionType::get(i64, paramTypes, false);
            func = llvm::Function::Create(defaultType, llvm::Function::ExternalLinkage, name, module_.get());
        }
    }

    if (!func) {
        errorReporter_.error(loc, "Undefined function: " + name);
        return nullptr;
    }

    // Ensure first_bool_to_string and first_unit_to_string receive i64 (runtime ABI)
    llvm::StringRef funcNameRef = func->getName();
    if ((funcNameRef == "first_bool_to_string" || funcNameRef == "first_unit_to_string") &&
        args.size() == 1 && args[0] && args[0]->getType()->isIntegerTy(1)) {
        args[0] = builder_->CreateZExt(args[0], i64, "arg.bool.i64");
    }

    if (func->getFunctionType() && func->getFunctionType()->getNumParams() == args.size()) {
        for (size_t i = 0; i < args.size(); ++i) {
            llvm::Type* pt = func->getFunctionType()->getParamType(static_cast<unsigned>(i));
            if (!args[i]) continue;
            llvm::Type* at = args[i]->getType();
            if (pt == at) continue;
            if (pt->isIntegerTy(64) && at->isPointerTy()) {
                args[i] = builder_->CreatePtrToInt(args[i], i64, "arg.i64");
            } else if (pt->isIntegerTy(64) && at->isIntegerTy(1)) {
                // Stdlib (e.g. first_bool_to_string) expects i64 for Bool; extend i1 to i64
                args[i] = builder_->CreateZExt(args[i], i64, "arg.bool.i64");
            } else if (pt->isDoubleTy() && at->isIntegerTy(64)) {
                args[i] = builder_->CreateSIToFP(args[i], llvm::Type::getDoubleTy(context_), "arg.f64");
            } else if (pt->isIntegerTy(64) && at->isDoubleTy()) {
                args[i] = builder_->CreateFPToSI(args[i], i64, "arg.i64");
            } else if (pt->isIntegerTy(1) && at->isIntegerTy(64)) {
                args[i] = builder_->CreateICmpNE(args[i], llvm::ConstantInt::get(i64, 0), "arg.bool");
            } else if (pt->isPointerTy() && at->isIntegerTy(64)) {
                llvm::AllocaInst* slot = builder_->CreateAlloca(llvm::Type::getInt64Ty(context_), nullptr, "scalar.arg");
                builder_->CreateAlignedStore(args[i], slot, llvm::Align(8));
                args[i] = builder_->CreateBitCast(slot, i8ptr, "scalar.arg.ptr");
            } else if (pt->isPointerTy() && at->isDoubleTy()) {
                llvm::AllocaInst* slot = builder_->CreateAlloca(llvm::Type::getDoubleTy(context_), nullptr, "scalar.arg");
                builder_->CreateAlignedStore(args[i], slot, llvm::Align(8));
                args[i] = builder_->CreateBitCast(slot, i8ptr, "scalar.arg.ptr");
            } else if (pt->isPointerTy() && at->isIntegerTy(1)) {
                llvm::AllocaInst* slot = builder_->CreateAlloca(llvm::Type::getInt1Ty(context_), nullptr, "scalar.arg");
                builder_->CreateAlignedStore(args[i], slot, llvm::Align(1));
                args[i] = builder_->CreateBitCast(slot, i8ptr, "scalar.arg.ptr");
            } else if (pt->isStructTy() && at->isPointerTy()) {
                args[i] = builder_->CreateLoad(pt, args[i], "loadrec");
            }
        }
    }

    llvm::Value* callValue = builder_->CreateCall(func, args,
        func->getReturnType()->isVoidTy() ? "" : "calltmp");
    if (tailCall) {
        if (auto* callInst = llvm::dyn_cast<llvm::CallInst>(callValue)) {
            callInst->setTailCall(true);
        }
    }
    // First Bool is i1; stdlib predicates return i64 (0/1) from C — convert to i1
    llvm::StringRef sym = func->getName();
    if (callValue && callValue->getType()->isIntegerTy(64) &&
        (sym == "first_char_is_alpha" || sym == "first_char_is_digit" || sym == "first_char_is_whitespace" ||
         sym == "first_char_is_upper" || sym == "first_char_is_lower" ||
         sym == "first_string_includes" || sym == "first_string_starts_with" || sym == "first_string_ends_with" ||
         sym == "first_hashmap_contains" || sym == "first_hashmap_int_contains"))
        callValue = builder_->CreateICmpNE(callValue, llvm::ConstantInt::get(i64, 0), "bool.from.i64");
    return callValue;
}

llvm::Value* IRGenerator::evaluateFunctionCall(ast::FunctionCallExpr* expr, bool tailCall) {
    std::string funcName = expr->hasResolvedFunctionName() ? expr->getResolvedFunctionName() : expr->getName();

    // Evaluate arguments first (so we can synthesize an extern declaration if needed).
    std::vector<llvm::Value*> args;
    const auto& argExprs = expr->getArgs();
    for (size_t i = 0; i < argExprs.size(); ++i) {
        llvm::Value* argValue = evaluateExpr(argExprs[i].get());
        if (!argValue) {
            return nullptr;
        }
        // Root-cause fix for head(xs)=0: for cons(1, cons(2, ...)), the outer call's first argument
        // can incorrectly evaluate to 0. Use the literal value from the AST when the first arg is an Int literal.
        if (isConsCall(funcName) && i == 0) {
            int64_t literalVal = 0;
            if (getConsFirstArgLiteral(argExprs[i].get(), literalVal)) {
                argValue = llvm::ConstantInt::get(context_, llvm::APInt(64, static_cast<uint64_t>(literalVal), true));
            }
        }
        args.push_back(argValue);
    }

    // Safety net: force cons first arg from AST literal (in case in-loop fix didn't apply).
    if (isConsCall(funcName) && !argExprs.empty() && args.size() >= 1 && args[0]) {
        int64_t literalVal = 0;
        if (getConsFirstArgLiteral(argExprs[0].get(), literalVal) && args[0]->getType()->isIntegerTy(64)) {
            args[0] = llvm::ConstantInt::get(context_, llvm::APInt(64, static_cast<uint64_t>(literalVal), true));
        }
    }

    // Option helpers: desugar some(x)/none() to real constructors Some(x)/None
    // so we don't depend on linking Prelude, and we use the ADT constructor layout.
    if (funcName == "none" && args.empty()) funcName = "None";
    if (funcName == "some" && args.size() == 1) funcName = "Some";

    // Constructor call (sum type): Name(arg1, ...) -> build tagged union (single heap block, inline payload)
    auto [adtAstType, tagIndex] = getConstructorIndex(funcName);
    if (adtAstType) {
        llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
        llvm::Type* payloadPtrType = llvm::PointerType::get(context_, 0);
        const llvm::DataLayout& DL = module_->getDataLayout();
        llvm::StructType* fullType = nullptr;
        llvm::Value* rawPtr = nullptr;
        if (!args.empty()) {
            // Use constructor's declared argument types for payload layout so it matches pattern matching.
            std::vector<llvm::Type*> fieldTypes;
            ast::Constructor* ctor = nullptr;
            for (const auto& c : adtAstType->getConstructors()) {
                if (c && c->getName() == funcName) { ctor = c.get(); break; }
            }
            if (ctor && ctor->getArgumentTypes().size() == args.size()) {
                for (const auto& at : ctor->getArgumentTypes()) {
                    llvm::Type* ft = nullptr;
                    if (currentTypeSubst_ && at.get()) {
                        auto subTy = substituteType(at.get(), *currentTypeSubst_);
                        if (subTy) ft = convertType(subTy.get());
                    }
                    if (!ft) ft = convertType(at.get());
                    fieldTypes.push_back(ft ? ft : llvm::PointerType::get(context_, 0));
                }
            }
            if (fieldTypes.size() != args.size()) {
                fieldTypes.clear();
                for (llvm::Value* v : args) fieldTypes.push_back(v->getType());
            }
            llvm::StructType* payloadStructType = createStructTypeSafe(context_, fieldTypes);
            fullType = createStructTypeSafe(context_, {tagType, payloadStructType});
            uint64_t fullSize = DL.getTypeAllocSize(fullType);
            rawPtr = builder_->CreateCall(
                getOrCreateFirstAlloc(),
                {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), fullSize)},
                "adtheap"
            );
            llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "adtstruct");
            llvm::Value* tagGep = builder_->CreateStructGEP(fullType, structPtr, 0, "tagptr");
            builder_->CreateAlignedStore(
                llvm::ConstantInt::get(context_, llvm::APInt(64, static_cast<uint64_t>(tagIndex))),
                tagGep, llvm::Align(8));
            llvm::Value* payloadPtr = builder_->CreateStructGEP(fullType, structPtr, 1, "payloadptr");
            for (size_t i = 0; i < args.size(); ++i) {
                llvm::Value* toStore = args[i];
                if (!toStore || toStore->getType()->isVoidTy()) continue;  // Unit payload: nothing to store
                llvm::Value* fieldPtr = builder_->CreateStructGEP(payloadStructType, payloadPtr, static_cast<unsigned>(i), "fieldptr");
                builder_->CreateAlignedStore(toStore, fieldPtr, llvm::Align(8));
            }
        } else {
            fullType = createStructTypeSafe(context_, std::vector<llvm::Type*>{tagType});
            uint64_t fullSize = DL.getTypeAllocSize(fullType);
            rawPtr = builder_->CreateCall(
                getOrCreateFirstAlloc(),
                {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), fullSize)},
                "adtheap"
            );
            llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "adtstruct");
            builder_->CreateAlignedStore(
                llvm::ConstantInt::get(context_, llvm::APInt(64, static_cast<uint64_t>(tagIndex))),
                builder_->CreateStructGEP(fullType, structPtr, 0, "tagptr"), llvm::Align(8));
        }
        return builder_->CreateBitCast(rawPtr, payloadPtrType, "adtptr");
    }

    // Phase 7.3: arrayLength and Array<Int> intrinsics; generic append/insertAt/map via runtime
    llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
    llvm::Type* f64 = llvm::Type::getDoubleTy(context_);
    llvm::Type* voidTy = llvm::Type::getVoidTy(context_);
    if (funcName == "arrayLength" && args.size() == 1) {
        auto it = arrayMetadata_.find(args[0]);
        if (it == arrayMetadata_.end()) {
            // array value often comes from a load (e.g. Option payload -> load ptr); key by the source slot
            // just like `evaluateArrayIndex` does.
            if (llvm::LoadInst* loadInst = llvm::dyn_cast<llvm::LoadInst>(args[0])) {
                it = arrayMetadata_.find(loadInst->getPointerOperand());
            }
        }
        if (it != arrayMetadata_.end()) {
            if (it->second.lengthAlloca)
                return builder_->CreateLoad(i64, it->second.lengthAlloca, "arraylen_dyn");
            // Known static size: return constant (also handles empty literal []).
            if (it->second.size > 0 || it->second.alloca)
                return builder_->getInt64(static_cast<int64_t>(it->second.size));
            // size==0 and no alloca: unknown-size parameter, fall through to runtime call.
        }
        // No metadata or unknown size: call runtime first_array_length(ptr, 0)
        llvm::Function* flen = module_->getFunction("first_array_length");
        if (!flen) {
            flen = llvm::Function::Create(
                llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                llvm::Function::ExternalLinkage, "first_array_length", module_.get());
        }
        llvm::Value* zero = builder_->getInt64(0);
        return builder_->CreateCall(flen, {args[0], zero}, "arraylen");
    }

    // Sigma type intrinsics: mkSigma(a, b) → struct{A,B}; projFst(p) → p.0; projSnd(p) → p.1
    if (funcName == "mkSigma" && args.size() == 2) {
        llvm::Value* fst = args[0];
        llvm::Value* snd = args[1];
        llvm::StructType* sty = llvm::StructType::get(context_, {fst->getType(), snd->getType()});
        llvm::Value* s = llvm::UndefValue::get(sty);
        s = builder_->CreateInsertValue(s, fst, {0u}, "sigma.fst");
        s = builder_->CreateInsertValue(s, snd, {1u}, "sigma.snd");
        return s;
    }
    if (funcName == "projFst" && args.size() == 1) {
        llvm::Value* p = args[0];
        if (!p || !p->getType()->isAggregateType()) return p;
        return builder_->CreateExtractValue(p, {0u}, "proj.fst");
    }
    if (funcName == "projSnd" && args.size() == 1) {
        llvm::Value* p = args[0];
        if (!p || !p->getType()->isAggregateType()) return p;
        return builder_->CreateExtractValue(p, {1u}, "proj.snd");
    }

    // Helper to resolve array metadata from an array value (e.g. args[0])
    auto resolveArrayMetadata = [this](llvm::Value* arrayVal) -> std::pair<llvm::AllocaInst*, int64_t> {
        auto it = arrayMetadata_.find(arrayVal);
        if (it != arrayMetadata_.end()) {
            int64_t len = it->second.lengthAlloca ? -1 : static_cast<int64_t>(it->second.size);
            return {it->second.alloca, len};
        }
        if (llvm::LoadInst* loadInst = llvm::dyn_cast<llvm::LoadInst>(arrayVal)) {
            it = arrayMetadata_.find(loadInst->getPointerOperand());
            if (it != arrayMetadata_.end()) {
                int64_t len = it->second.lengthAlloca ? -1 : static_cast<int64_t>(it->second.size);
                return {it->second.alloca, len};
            }
        }
        for (const auto& varPair : localVars_) {
            it = arrayMetadata_.find(varPair.second);
            if (it != arrayMetadata_.end()) {
                int64_t len = it->second.lengthAlloca ? -1 : static_cast<int64_t>(it->second.size);
                return {it->second.alloca, len};
            }
        }
        return {nullptr, 0};
    };

    // Get (basePtr, lenVal) for Array ops: from metadata or via first_array_length(ptr, 0)
    auto getArrayBaseAndLength = [this, i8ptr, i64, resolveArrayMetadata](llvm::Value* arrayArg) -> std::pair<llvm::Value*, llvm::Value*> {
        llvm::Type* i64ptr = llvm::PointerType::get(context_, 0);
        auto [baseAlloca, len] = resolveArrayMetadata(arrayArg);
        if (baseAlloca) {
            llvm::Value* lenVal = nullptr;
            if (len >= 0) {
                lenVal = builder_->getInt64(len);
            } else {
                // Dynamic length: find metadata by alloca and load from lengthAlloca
                for (const auto& [val, meta] : arrayMetadata_) {
                    if (meta.alloca == baseAlloca && meta.lengthAlloca) {
                        lenVal = builder_->CreateLoad(i64, meta.lengthAlloca, "dynlen");
                        break;
                    }
                }
            }
            if (lenVal) {
                llvm::Value* basePtr = builder_->CreateBitCast(baseAlloca, i64ptr, "arrbase");
                return {basePtr, lenVal};
            }
        }
        llvm::Function* flen = module_->getFunction("first_array_length");
        if (!flen) flen = llvm::Function::Create(
            llvm::FunctionType::get(i64, {i8ptr, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_length", module_.get());
        llvm::Value* lenVal = builder_->CreateCall(flen, {arrayArg, builder_->getInt64(0)}, "arrlen");
        llvm::Value* basePtr = builder_->CreateBitCast(arrayArg, i64ptr, "arrbase");
        return {basePtr, lenVal};
    };

    // arrayReduceIntSum(arr: Array<Int>) -> Int
    if (funcName == "arrayReduceIntSum" && args.size() == 1) {
        auto [basePtr, lenVal] = getArrayBaseAndLength(args[0]);
        llvm::Type* i64ptr = llvm::PointerType::get(context_, 0);
        llvm::Function* fn = module_->getFunction("first_array_reduce_int_sum");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i64, {i64ptr, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_reduce_int_sum", module_.get());
        return builder_->CreateCall(fn, {basePtr, lenVal}, "reduce_sum");
    }

    // arrayMapIntDouble(arr: Array<Int>) -> Array<Int>
    if (funcName == "arrayMapIntDouble" && args.size() == 1) {
        auto [basePtr, lenVal] = getArrayBaseAndLength(args[0]);
        llvm::Type* i64ptr = llvm::PointerType::get(context_, 0);
        llvm::Function* fn = module_->getFunction("first_array_map_int_double");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i64ptr, {i64ptr, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_map_int_double", module_.get());
        llvm::Value* outPtr = builder_->CreateCall(fn, {basePtr, lenVal}, "map_out");
        if (!outPtr) return nullptr;
        llvm::AllocaInst* resultAlloca = builder_->CreateAlloca(i64, lenVal, "map_result");
        llvm::BasicBlock* mapEntry = builder_->GetInsertBlock();
        llvm::BasicBlock* loopCond = llvm::BasicBlock::Create(context_, "map_loop_cond", currentFunction_);
        llvm::BasicBlock* loopBody = llvm::BasicBlock::Create(context_, "map_loop_body", currentFunction_);
        llvm::BasicBlock* loopEnd = llvm::BasicBlock::Create(context_, "map_loop_end", currentFunction_);
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopCond);
        llvm::PHINode* iPhi = builder_->CreatePHI(i64, 2, "i");
        iPhi->addIncoming(builder_->getInt64(0), mapEntry);
        llvm::Value* cmp = builder_->CreateICmpSLT(iPhi, lenVal, "cmp");
        builder_->CreateCondBr(cmp, loopBody, loopEnd);
        builder_->SetInsertPoint(loopBody);
        llvm::Value* srcElem = builder_->CreateLoad(i64, builder_->CreateGEP(i64, outPtr, iPhi), "mapelem");
        llvm::Value* dstGep = builder_->CreateGEP(i64, resultAlloca, iPhi, "dst");
        builder_->CreateStore(srcElem, dstGep);
        llvm::Value* iNext = builder_->CreateAdd(iPhi, builder_->getInt64(1), "i_next");
        iPhi->addIncoming(iNext, loopBody);
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopEnd);
        ArrayMetadata meta;
        meta.elementType = i64;
        meta.size = 0;
        meta.alloca = resultAlloca;
        arrayMetadata_[resultAlloca] = meta;
        arrayMetadata_[builder_->CreateBitCast(resultAlloca, i8ptr)] = meta;
        return builder_->CreateBitCast(resultAlloca, i8ptr, "map_arr");
    }

    // arrayFilterIntPositive(arr: Array<Int>) -> Array<Int>
    if (funcName == "arrayFilterIntPositive" && args.size() == 1) {
        auto [basePtr, lenVal] = getArrayBaseAndLength(args[0]);
        llvm::Type* i64ptr = llvm::PointerType::get(context_, 0);
        llvm::AllocaInst* outLenAlloca = builder_->CreateAlloca(i64, nullptr, "out_len");
        llvm::Function* fn = module_->getFunction("first_array_filter_int_positive");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i64ptr, {i64ptr, i64, llvm::PointerType::get(context_, 0)}, false),
            llvm::Function::ExternalLinkage, "first_array_filter_int_positive", module_.get());
        llvm::Value* outPtr = builder_->CreateCall(fn, {basePtr, lenVal, outLenAlloca}, "filter_out");
        llvm::Value* outLenVal = builder_->CreateLoad(i64, outLenAlloca, "out_len_val");
        llvm::Value* outLenZero = builder_->CreateICmpEQ(outLenVal, builder_->getInt64(0), "is_zero");
        llvm::BasicBlock* hasResult = llvm::BasicBlock::Create(context_, "filter_has", currentFunction_);
        llvm::BasicBlock* emptyResult = llvm::BasicBlock::Create(context_, "filter_empty", currentFunction_);
        llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "filter_merge", currentFunction_);
        builder_->CreateCondBr(outLenZero, emptyResult, hasResult);
        builder_->SetInsertPoint(hasResult);
        llvm::AllocaInst* resultAlloca = builder_->CreateAlloca(i64, outLenVal, "filter_result");
        llvm::BasicBlock* loopCond = llvm::BasicBlock::Create(context_, "filter_loop_cond", currentFunction_);
        llvm::BasicBlock* loopBody = llvm::BasicBlock::Create(context_, "filter_loop_body", currentFunction_);
        llvm::BasicBlock* loopEnd = llvm::BasicBlock::Create(context_, "filter_loop_end", currentFunction_);
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopCond);
        llvm::PHINode* iPhi = builder_->CreatePHI(i64, 2, "i");
        iPhi->addIncoming(builder_->getInt64(0), hasResult);
        llvm::Value* cmp = builder_->CreateICmpSLT(iPhi, outLenVal, "cmp");
        builder_->CreateCondBr(cmp, loopBody, loopEnd);
        builder_->SetInsertPoint(loopBody);
        llvm::Value* srcElem = builder_->CreateLoad(i64, builder_->CreateGEP(i64, outPtr, iPhi), "felem");
        llvm::Value* dstGep = builder_->CreateGEP(i64, resultAlloca, iPhi, "fdst");
        builder_->CreateStore(srcElem, dstGep);
        llvm::Value* iNext = builder_->CreateAdd(iPhi, builder_->getInt64(1), "i_next");
        iPhi->addIncoming(iNext, loopBody);
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopEnd);
        ArrayMetadata meta;
        meta.elementType = i64;
        meta.size = 0;
        meta.alloca = resultAlloca;
        arrayMetadata_[resultAlloca] = meta;
        arrayMetadata_[builder_->CreateBitCast(resultAlloca, i8ptr)] = meta;
        llvm::Value* resultPtr = builder_->CreateBitCast(resultAlloca, i8ptr, "filter_arr");
        builder_->CreateBr(mergeBB);
        builder_->SetInsertPoint(emptyResult);
        llvm::AllocaInst* emptyAlloca = builder_->CreateAlloca(llvm::ArrayType::get(i64, 1), nullptr, "empty_arr");
        ArrayMetadata emptyMeta;
        emptyMeta.elementType = i64;
        emptyMeta.size = 0;
        emptyMeta.alloca = emptyAlloca;
        arrayMetadata_[emptyAlloca] = emptyMeta;
        arrayMetadata_[builder_->CreateBitCast(emptyAlloca, i8ptr)] = emptyMeta;
        llvm::Value* emptyPtr = builder_->CreateBitCast(emptyAlloca, i8ptr);
        builder_->CreateBr(mergeBB);
        builder_->SetInsertPoint(mergeBB);
        llvm::PHINode* phi = builder_->CreatePHI(i8ptr, 2, "filter_phi");
        phi->addIncoming(resultPtr, loopEnd);
        phi->addIncoming(emptyPtr, emptyResult);
        return phi;
    }

    // insertAt<T>(a, value, position) -> Option<Array<T>>; deleteAt<T>(a, position) -> Option<Array<T>>
    const llvm::DataLayout& DL = module_->getDataLayout();
    auto buildOptionFromPtr = [this, i8ptr, i64, &DL](llvm::Value* ptr, bool isNone) -> llvm::Value* {
        auto [optAdt, noneTag] = getConstructorIndex("None");
        auto [optAdtSome, someTag] = getConstructorIndex("Some");
        (void)optAdt;
        (void)optAdtSome;
        llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
        if (isNone || !ptr) {
            llvm::StructType* noneType = createStructTypeSafe(context_, {tagType});
            uint64_t sz = DL.getTypeAllocSize(noneType);
            llvm::Value* rawPtr = builder_->CreateCall(
                getOrCreateFirstAlloc(),
                {llvm::ConstantInt::get(i64, static_cast<uint64_t>(sz))},
                "option_none");
            llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "noneptr");
            llvm::Value* tagGep = builder_->CreateStructGEP(noneType, builder_->CreateBitCast(structPtr, llvm::PointerType::get(context_, 0)), 0, "tag");
            builder_->CreateAlignedStore(llvm::ConstantInt::get(context_, llvm::APInt(64, noneTag)), tagGep, llvm::Align(8));
            return builder_->CreateBitCast(structPtr, i8ptr, "option_none_val");
        }
        llvm::StructType* somePayload = createStructTypeSafe(context_, {llvm::PointerType::get(context_, 0)});
        llvm::StructType* someType = createStructTypeSafe(context_, {tagType, somePayload});
        uint64_t fullSz = DL.getTypeAllocSize(someType);
        llvm::Value* rawPtr = builder_->CreateCall(
            getOrCreateFirstAlloc(),
            {llvm::ConstantInt::get(i64, static_cast<uint64_t>(fullSz))},
            "option_some");
        llvm::StructType* someTypeCast = createStructTypeSafe(context_, {tagType, somePayload});
        llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "someptr");
        llvm::Value* typedPtr = builder_->CreateBitCast(structPtr, llvm::PointerType::get(context_, 0), "sometyped");
        llvm::Value* tagGep = builder_->CreateStructGEP(someTypeCast, typedPtr, 0, "tag");
        builder_->CreateAlignedStore(llvm::ConstantInt::get(context_, llvm::APInt(64, someTag)), tagGep, llvm::Align(8));
        llvm::Value* payloadGep = builder_->CreateStructGEP(someTypeCast, typedPtr, 1, "payload");
        llvm::Value* elemGep = builder_->CreateStructGEP(somePayload, payloadGep, 0, "elem");
        builder_->CreateStore(ptr, elemGep);
        // Preserve array metadata across Option wrappers: later `match Some(a)` loads from `elemGep`.
        // Key by the field pointer so LoadInst->getPointerOperand() can recover it.
        auto arrIt = arrayMetadata_.find(ptr);
        if (arrIt != arrayMetadata_.end()) {
            arrayMetadata_[elemGep] = arrIt->second;
        }
        return builder_->CreateBitCast(structPtr, i8ptr, "option_some_val");
    };
    // arrayAppend(arr, v) → Array<T>: append v to arr, returning the new array.
    // Uses first_array_insert_at with pos = current length. Returns raw pointer (not Option).
    if (funcName == "arrayAppend" && args.size() == 2) {
        llvm::Type* elemLlvm = nullptr;
        {
            const auto& inf = expr->getInferredTypeArgs();
            if (!inf.empty() && inf[0]) {
                ast::Type* et = inf[0].get();
                std::unique_ptr<ast::Type> sub;
                if (currentTypeSubst_) {
                    sub = substituteType(et, *currentTypeSubst_);
                    if (sub) et = sub.get();
                }
                elemLlvm = convertType(et);
            }
        }
        if (!elemLlvm) {
            llvm::Value* arrV = args[0];
            auto metaIt = arrayMetadata_.find(arrV);
            if (metaIt == arrayMetadata_.end())
                if (auto* li = llvm::dyn_cast<llvm::LoadInst>(arrV))
                    metaIt = arrayMetadata_.find(li->getPointerOperand());
            if (metaIt != arrayMetadata_.end() && metaIt->second.elementType)
                elemLlvm = metaIt->second.elementType;
        }
        if (!elemLlvm) elemLlvm = args[1]->getType();
        if (!elemLlvm) return nullptr;
        uint64_t elemSize = DL.getTypeAllocSize(elemLlvm);
        llvm::Value* arrPtr = args[0];
        llvm::Value* lenVal = nullptr;
        {
            auto metaIt = arrayMetadata_.find(arrPtr);
            if (metaIt == arrayMetadata_.end())
                if (auto* li = llvm::dyn_cast<llvm::LoadInst>(arrPtr))
                    metaIt = arrayMetadata_.find(li->getPointerOperand());
            if (metaIt != arrayMetadata_.end()) {
                const ArrayMetadata& meta = metaIt->second;
                if (meta.lengthAlloca)
                    lenVal = builder_->CreateLoad(i64, meta.lengthAlloca, "arrlen");
                else if (meta.size > 0 || meta.alloca)
                    lenVal = builder_->getInt64(static_cast<int64_t>(meta.size));
            }
        }
        if (!lenVal) {
            llvm::Function* flen = module_->getFunction("first_array_length");
            if (!flen) flen = llvm::Function::Create(
                llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                llvm::Function::ExternalLinkage, "first_array_length", module_.get());
            lenVal = builder_->CreateCall(flen, {arrPtr, builder_->getInt64(0)}, "arrlen");
        }
        llvm::AllocaInst* valueSlot = builder_->CreateAlloca(elemLlvm, nullptr, "append_value");
        llvm::Value* elemToStore = args[1];
        if (args[1]->getType() != elemLlvm) {
            if (args[1]->getType()->isPointerTy() && elemLlvm->isIntegerTy(64)) {
                // Integer values are packed into ptr-typed words in ADT payloads; extract via PtrToInt.
                elemToStore = builder_->CreatePtrToInt(args[1], elemLlvm, "elem_as_int");
            } else if (args[1]->getType()->isIntegerTy(64) && elemLlvm->isPointerTy()) {
                elemToStore = builder_->CreateIntToPtr(args[1], elemLlvm, "elem_as_ptr");
            }
        }
        builder_->CreateStore(elemToStore, valueSlot);
        llvm::Function* fn = module_->getFunction("first_array_insert_at");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64, i8ptr, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_insert_at", module_.get());
        llvm::Value* newArr = builder_->CreateCall(fn, {
            arrPtr, lenVal, lenVal,
            builder_->CreateBitCast(valueSlot, i8ptr, "valueptr"),
            builder_->getInt64(static_cast<int64_t>(elemSize))
        }, "append_result");
        ArrayMetadata outMeta;
        outMeta.elementType = elemLlvm;
        outMeta.size = 0;
        outMeta.alloca = nullptr;
        outMeta.lengthAlloca = builder_->CreateAlloca(i64, nullptr, "append_len");
        llvm::Value* newLen = builder_->CreateAdd(lenVal, builder_->getInt64(1), "newlen");
        builder_->CreateStore(newLen, outMeta.lengthAlloca);
        arrayMetadata_[newArr] = outMeta;
        return newArr;
    }
    if (funcName == "insertAt" && args.size() == 3) {
        // Derive element LLVM type. inferredTypeArgs is set by type checker only when the
        // call site was type-checked (not for functions in imported modules). Fall back to
        // array metadata or the element arg's direct LLVM type.
        llvm::Type* elemLlvm = nullptr;
        const auto& insertInferred = expr->getInferredTypeArgs();
        if (!insertInferred.empty() && insertInferred[0]) {
            ast::Type* elemType = insertInferred[0].get();
            std::unique_ptr<ast::Type> insertElemSubStorage;
            if (currentTypeSubst_) {
                insertElemSubStorage = substituteType(elemType, *currentTypeSubst_);
                if (insertElemSubStorage) elemType = insertElemSubStorage.get();
            }
            elemLlvm = convertType(elemType);
        }
        if (!elemLlvm) {
            // Try array metadata for args[0]
            llvm::Value* arrV = args[0];
            auto metaIt = arrayMetadata_.find(arrV);
            if (metaIt == arrayMetadata_.end()) {
                if (auto* li = llvm::dyn_cast<llvm::LoadInst>(arrV))
                    metaIt = arrayMetadata_.find(li->getPointerOperand());
            }
            if (metaIt != arrayMetadata_.end() && metaIt->second.elementType)
                elemLlvm = metaIt->second.elementType;
        }
        if (!elemLlvm) {
            // Last resort: use element arg's direct LLVM type (works for primitives).
            elemLlvm = args[1]->getType();
        }
        if (!elemLlvm) return nullptr;
        uint64_t elemSize = DL.getTypeAllocSize(elemLlvm);
        llvm::Value* arrPtr = args[0];
        // Resolve array length from metadata when available (stack-backed or synthetic),
        // otherwise fall back to runtime first_array_length(ptr, 0).
        llvm::Value* lenVal = nullptr;
        auto lenMetaIt = arrayMetadata_.find(arrPtr);
        if (lenMetaIt == arrayMetadata_.end()) {
            if (llvm::LoadInst* loadInst = llvm::dyn_cast<llvm::LoadInst>(arrPtr)) {
                lenMetaIt = arrayMetadata_.find(loadInst->getPointerOperand());
            }
        }
        if (lenMetaIt != arrayMetadata_.end()) {
            const ArrayMetadata& meta = lenMetaIt->second;
            if (meta.lengthAlloca) {
                lenVal = builder_->CreateLoad(i64, meta.lengthAlloca, "arrlen");
            } else if (meta.size > 0 || meta.alloca) {
                lenVal = builder_->getInt64(static_cast<int64_t>(meta.size));
            }
            // else size==0 and no alloca: unknown-size parameter, fall through to runtime.
        }
        if (!lenVal) {
            llvm::Function* flen = module_->getFunction("first_array_length");
            if (!flen) {
                flen = llvm::Function::Create(
                    llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                    llvm::Function::ExternalLinkage, "first_array_length", module_.get());
            }
            lenVal = builder_->CreateCall(flen, {arrPtr, builder_->getInt64(0)}, "arrlen");
        }
        llvm::Value* posVal = args[2];
        llvm::AllocaInst* valueSlot = builder_->CreateAlloca(elemLlvm, nullptr, "insert_value");
        // Store element value: for primitive types args[1] IS the value; for heap-boxed
        // structs/records args[1] is a pointer to the data — load it first.
        if (args[1]->getType() == elemLlvm) {
            builder_->CreateStore(args[1], valueSlot);
        } else if (args[1]->getType()->isPointerTy() && !elemLlvm->isPointerTy()) {
            llvm::Value* loaded = builder_->CreateLoad(elemLlvm, args[1], "elem_load");
            builder_->CreateStore(loaded, valueSlot);
        } else {
            builder_->CreateStore(args[1], valueSlot);
        }
        llvm::Function* fn = module_->getFunction("first_array_insert_at");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64, i8ptr, llvm::Type::getInt64Ty(context_)}, false),
            llvm::Function::ExternalLinkage, "first_array_insert_at", module_.get());
        llvm::Value* result = builder_->CreateCall(fn, {
            arrPtr, lenVal, posVal,
            builder_->CreateBitCast(valueSlot, i8ptr, "valueptr"),
            builder_->getInt64(static_cast<int64_t>(elemSize))
        }, "insert_at_result");

        // Track resulting heap array length so `arrayLength` works on values returned by the runtime.
        // (We do not currently track base pointer/layout for indexing; this only provides length.)
        ArrayMetadata outMeta;
        outMeta.elementType = elemLlvm;
        outMeta.size = 0;
        outMeta.alloca = nullptr;
        outMeta.lengthAlloca = builder_->CreateAlloca(i64, nullptr, "insert_len");
        llvm::Value* newLen = builder_->CreateAdd(lenVal, builder_->getInt64(1), "newlen");
        builder_->CreateStore(newLen, outMeta.lengthAlloca);
        arrayMetadata_[result] = outMeta;
        arrayMetadata_[builder_->CreateBitCast(result, i8ptr)] = outMeta;

        llvm::Value* isNull = builder_->CreateICmpEQ(result, llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(i8ptr)), "is_none");
        llvm::BasicBlock* someBB = llvm::BasicBlock::Create(context_, "insert_some", currentFunction_);
        llvm::BasicBlock* noneBB = llvm::BasicBlock::Create(context_, "insert_none", currentFunction_);
        llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "insert_merge", currentFunction_);
        builder_->CreateCondBr(isNull, noneBB, someBB);
        builder_->SetInsertPoint(noneBB);
        llvm::Value* noneVal = buildOptionFromPtr(nullptr, true);
        builder_->CreateBr(mergeBB);
        builder_->SetInsertPoint(someBB);
        llvm::Value* someVal = buildOptionFromPtr(result, false);
        arrayMetadata_[someVal] = outMeta;
        arrayMetadata_[builder_->CreateBitCast(someVal, i8ptr, "some_arrcast")] = outMeta;
        builder_->CreateBr(mergeBB);
        builder_->SetInsertPoint(mergeBB);
        llvm::PHINode* phi = builder_->CreatePHI(i8ptr, 2, "option_result");
        phi->addIncoming(noneVal, noneBB);
        phi->addIncoming(someVal, someBB);
        arrayMetadata_[phi] = outMeta;
        arrayMetadata_[builder_->CreateBitCast(phi, i8ptr, "option_phi_arrcast")] = outMeta;
        return phi;
    }
    if (funcName == "deleteAt" && args.size() == 2) {
        const auto& deleteInferred = expr->getInferredTypeArgs();
        if (deleteInferred.empty() || !deleteInferred[0]) return nullptr;
        ast::Type* elemType = deleteInferred[0].get();
        std::unique_ptr<ast::Type> deleteElemSubStorage;
        if (currentTypeSubst_) {
            deleteElemSubStorage = substituteType(elemType, *currentTypeSubst_);
            if (deleteElemSubStorage) elemType = deleteElemSubStorage.get();
        }
        llvm::Type* elemLlvm = convertType(elemType);
        if (!elemLlvm) return nullptr;
        uint64_t elemSize = DL.getTypeAllocSize(elemLlvm);
        llvm::Value* arrPtr = args[0];
        // Resolve array length from metadata when available, else call runtime helper.
        llvm::Value* lenVal = nullptr;
        auto lenMetaIt = arrayMetadata_.find(arrPtr);
        if (lenMetaIt == arrayMetadata_.end()) {
            if (llvm::LoadInst* loadInst = llvm::dyn_cast<llvm::LoadInst>(arrPtr)) {
                lenMetaIt = arrayMetadata_.find(loadInst->getPointerOperand());
            }
        }
        if (lenMetaIt != arrayMetadata_.end()) {
            const ArrayMetadata& meta = lenMetaIt->second;
            if (meta.lengthAlloca) {
                lenVal = builder_->CreateLoad(i64, meta.lengthAlloca, "arrlen");
            } else {
                lenVal = builder_->getInt64(static_cast<int64_t>(meta.size));
            }
        } else {
            llvm::Function* flen = module_->getFunction("first_array_length");
            if (!flen) {
                flen = llvm::Function::Create(
                    llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                    llvm::Function::ExternalLinkage, "first_array_length", module_.get());
            }
            lenVal = builder_->CreateCall(flen, {arrPtr, builder_->getInt64(0)}, "arrlen");
        }
        llvm::Function* fn = module_->getFunction("first_array_delete_at");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64, llvm::Type::getInt64Ty(context_)}, false),
            llvm::Function::ExternalLinkage, "first_array_delete_at", module_.get());
        llvm::Value* result = builder_->CreateCall(fn, {arrPtr, lenVal, args[1], builder_->getInt64(static_cast<int64_t>(elemSize))}, "delete_at_result");

        // Track resulting heap array length so `arrayLength` works on values returned by the runtime.
        ArrayMetadata outMeta;
        outMeta.elementType = elemLlvm;
        outMeta.size = 0;
        outMeta.alloca = nullptr;
        outMeta.lengthAlloca = builder_->CreateAlloca(i64, nullptr, "delete_len");
        llvm::Value* newLen = builder_->CreateSub(lenVal, builder_->getInt64(1), "newlen");
        builder_->CreateStore(newLen, outMeta.lengthAlloca);
        arrayMetadata_[result] = outMeta;
        arrayMetadata_[builder_->CreateBitCast(result, i8ptr)] = outMeta;

        llvm::Value* isNull = builder_->CreateICmpEQ(result, llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(i8ptr)), "is_none");
        llvm::BasicBlock* someBB = llvm::BasicBlock::Create(context_, "del_some", currentFunction_);
        llvm::BasicBlock* noneBB = llvm::BasicBlock::Create(context_, "del_none", currentFunction_);
        llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "del_merge", currentFunction_);
        builder_->CreateCondBr(isNull, noneBB, someBB);
        builder_->SetInsertPoint(noneBB);
        llvm::Value* noneVal = buildOptionFromPtr(nullptr, true);
        builder_->CreateBr(mergeBB);
        builder_->SetInsertPoint(someBB);
        llvm::Value* someVal = buildOptionFromPtr(result, false);
        arrayMetadata_[someVal] = outMeta;
        arrayMetadata_[builder_->CreateBitCast(someVal, i8ptr, "del_some_arrcast")] = outMeta;
        builder_->CreateBr(mergeBB);
        builder_->SetInsertPoint(mergeBB);
        llvm::PHINode* phi = builder_->CreatePHI(i8ptr, 2, "option_result");
        phi->addIncoming(noneVal, noneBB);
        phi->addIncoming(someVal, someBB);
        arrayMetadata_[phi] = outMeta;
        arrayMetadata_[builder_->CreateBitCast(phi, i8ptr, "del_option_phi_arrcast")] = outMeta;
        return phi;
    }

    // arrayTake<T>(arr, n) → first n elements (passes elem_size as 3rd arg like insertAt/deleteAt)
    if (funcName == "arrayTake" && args.size() == 2) {
        const auto& tdInferred = expr->getInferredTypeArgs();
        if (tdInferred.empty() || !tdInferred[0]) return nullptr;
        ast::Type* elemType = tdInferred[0].get();
        std::unique_ptr<ast::Type> subStorage;
        if (currentTypeSubst_) {
            subStorage = substituteType(elemType, *currentTypeSubst_);
            if (subStorage) elemType = subStorage.get();
        }
        llvm::Type* elemLlvm = convertType(elemType);
        if (!elemLlvm) return nullptr;
        uint64_t elemSize = DL.getTypeAllocSize(elemLlvm);
        llvm::Function* fn = module_->getFunction("first_array_take");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_take", module_.get());
        llvm::Value* result = builder_->CreateCall(fn,
            {args[0], args[1], builder_->getInt64(static_cast<int64_t>(elemSize))}, "arr_take");
        ArrayMetadata outMeta;
        outMeta.elementType = elemLlvm;
        outMeta.size = 0;
        outMeta.alloca = nullptr;
        outMeta.lengthAlloca = nullptr;
        arrayMetadata_[result] = outMeta;
        return result;
    }
    // arrayDrop<T>(arr, n) → elements after the first n
    if (funcName == "arrayDrop" && args.size() == 2) {
        const auto& tdInferred = expr->getInferredTypeArgs();
        if (tdInferred.empty() || !tdInferred[0]) return nullptr;
        ast::Type* elemType = tdInferred[0].get();
        std::unique_ptr<ast::Type> subStorage;
        if (currentTypeSubst_) {
            subStorage = substituteType(elemType, *currentTypeSubst_);
            if (subStorage) elemType = subStorage.get();
        }
        llvm::Type* elemLlvm = convertType(elemType);
        if (!elemLlvm) return nullptr;
        uint64_t elemSize = DL.getTypeAllocSize(elemLlvm);
        llvm::Function* fn = module_->getFunction("first_array_drop");
        if (!fn) fn = llvm::Function::Create(
            llvm::FunctionType::get(i8ptr, {i8ptr, i64, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_drop", module_.get());
        llvm::Value* result = builder_->CreateCall(fn,
            {args[0], args[1], builder_->getInt64(static_cast<int64_t>(elemSize))}, "arr_drop");
        ArrayMetadata outMeta;
        outMeta.elementType = elemLlvm;
        outMeta.size = 0;
        outMeta.alloca = nullptr;
        outMeta.lengthAlloca = nullptr;
        arrayMetadata_[result] = outMeta;
        return result;
    }

    // HashMap operations: dispatch to int-keyed or string-keyed C functions based on inferred K type
    {
        static const char* const kHmFuncs[] = {
            "newMap","hashmapNew","mapInsert","hashmapInsert",
            "mapGet","hashmapGet","mapContains","hashmapContains",
            "mapRemove","hashmapRemove","mapSize","hashmapSize",
            "mapKeys","hashmapKeys","mapValues","hashmapValues",
            "mapFree","hashmapFree", nullptr
        };
        bool isHm = false;
        for (const char* const* p = kHmFuncs; *p; ++p)
            if (funcName == *p) { isHm = true; break; }
        if (isHm) {
            // Determine whether K=Int from expr's inferred type args (inferred[0] = K)
            bool useInt = false;
            const auto& hmInferred = expr->getInferredTypeArgs();
            if (!hmInferred.empty() && hmInferred[0]) {
                ast::Type* kt = hmInferred[0].get();
                if (currentTypeSubst_) {
                    auto sub = substituteType(kt, *currentTypeSubst_);
                    if (sub) kt = sub.get();
                }
                if (auto* p = dynamic_cast<ast::PrimitiveType*>(kt))
                    useInt = (p->getKind() == ast::PrimitiveType::Kind::Int);
            }
            std::string cFunc;
            llvm::FunctionType* ft = nullptr;
            const bool isNew = (funcName == "newMap" || funcName == "hashmapNew");
            const bool isInsert = (funcName == "mapInsert" || funcName == "hashmapInsert");
            const bool isGet = (funcName == "mapGet" || funcName == "hashmapGet");
            const bool isCont = (funcName == "mapContains" || funcName == "hashmapContains");
            const bool isRem = (funcName == "mapRemove" || funcName == "hashmapRemove");
            const bool isSz = (funcName == "mapSize" || funcName == "hashmapSize");
            const bool isKeys = (funcName == "mapKeys" || funcName == "hashmapKeys");
            const bool isVals = (funcName == "mapValues" || funcName == "hashmapValues");
            const bool isFree = (funcName == "mapFree" || funcName == "hashmapFree");
            if (isNew) {
                cFunc = useInt ? "first_hashmap_int_new" : "first_hashmap_new";
                ft = llvm::FunctionType::get(i64, {}, false);
            } else if (isInsert) {
                if (useInt) {
                    cFunc = "first_hashmap_int_insert";
                    ft = llvm::FunctionType::get(voidTy, {i64, i64, i64}, false);
                } else {
                    cFunc = "first_hashmap_insert";
                    ft = llvm::FunctionType::get(voidTy, {i64, i8ptr, i64}, false);
                }
            } else if (isGet) {
                if (useInt) {
                    cFunc = "first_hashmap_int_get";
                    ft = llvm::FunctionType::get(i64, {i64, i64}, false);
                } else {
                    cFunc = "first_hashmap_get";
                    ft = llvm::FunctionType::get(i64, {i64, i8ptr}, false);
                }
            } else if (isCont) {
                if (useInt) {
                    cFunc = "first_hashmap_int_contains";
                    ft = llvm::FunctionType::get(i64, {i64, i64}, false);
                } else {
                    cFunc = "first_hashmap_contains";
                    ft = llvm::FunctionType::get(i64, {i64, i8ptr}, false);
                }
            } else if (isRem) {
                if (useInt) {
                    cFunc = "first_hashmap_int_remove";
                    ft = llvm::FunctionType::get(voidTy, {i64, i64}, false);
                } else {
                    cFunc = "first_hashmap_remove";
                    ft = llvm::FunctionType::get(voidTy, {i64, i8ptr}, false);
                }
            } else if (isSz) {
                cFunc = useInt ? "first_hashmap_int_size" : "first_hashmap_size";
                ft = llvm::FunctionType::get(i64, {i64}, false);
            } else if (isKeys) {
                cFunc = useInt ? "first_hashmap_int_keys" : "first_hashmap_keys";
                ft = llvm::FunctionType::get(i8ptr, {i64}, false);
            } else if (isVals) {
                cFunc = useInt ? "first_hashmap_int_values" : "first_hashmap_values";
                ft = llvm::FunctionType::get(i8ptr, {i64}, false);
            } else if (isFree) {
                cFunc = useInt ? "first_hashmap_int_free" : "first_hashmap_free";
                ft = llvm::FunctionType::get(voidTy, {i64}, false);
            }
            if (ft && !cFunc.empty()) {
                llvm::Function* fn = module_->getFunction(cFunc);
                if (!fn) fn = llvm::Function::Create(ft, llvm::Function::ExternalLinkage, cFunc, module_.get());
                // Coerce args to expected parameter types
                std::vector<llvm::Value*> callArgs = args;
                for (unsigned ci = 0; ci < (unsigned)callArgs.size() && ci < ft->getNumParams(); ++ci) {
                    if (!callArgs[ci]) continue;
                    llvm::Type* pt = ft->getParamType(ci);
                    llvm::Type* at = callArgs[ci]->getType();
                    if (pt == at) continue;
                    if (pt->isIntegerTy(64) && at->isPointerTy())
                        callArgs[ci] = builder_->CreatePtrToInt(callArgs[ci], i64, "hm.i64");
                    else if (pt->isPointerTy() && at->isIntegerTy(64)) {
                        llvm::AllocaInst* slot = builder_->CreateAlloca(i64, nullptr, "hm.slot");
                        builder_->CreateStore(callArgs[ci], slot);
                        callArgs[ci] = builder_->CreateBitCast(slot, i8ptr, "hm.ptr");
                    } else if (pt->isIntegerTy(64) && at->isIntegerTy(1))
                        callArgs[ci] = builder_->CreateZExt(callArgs[ci], i64, "hm.zext");
                }
                llvm::Value* result = builder_->CreateCall(fn, callArgs,
                    fn->getReturnType()->isVoidTy() ? "" : "hm_r");
                if (result && isCont)
                    result = builder_->CreateICmpNE(result, llvm::ConstantInt::get(i64, 0), "hm_bool");
                return result;
            }
        }
    }

    // reduce<T,U>(a, init, f: (acc:U, cur:T)->U) -> U  (foldLeft)
    if (funcName == "reduce" && args.size() == 3) {
        const auto& redInferred = expr->getInferredTypeArgs();
        // Keep substituted type storage alive so raw pointers remain valid.
        std::unique_ptr<ast::Type> substElemStorage, substRetStorage;
        llvm::Type* elemLlvm = nullptr;
        llvm::Type* retLlvm = nullptr;
        if (redInferred.size() >= 2 && redInferred[0] && redInferred[1]) {
            ast::Type* elemType = redInferred[0].get();
            ast::Type* retType = redInferred[1].get();
            if (currentTypeSubst_) {
                substElemStorage = substituteType(elemType, *currentTypeSubst_);
                if (substElemStorage) elemType = substElemStorage.get();
                substRetStorage = substituteType(retType, *currentTypeSubst_);
                if (substRetStorage) retType = substRetStorage.get();
            }
            elemLlvm = convertType(elemType);
            retLlvm = convertType(retType);
        }
        // Fallback: infer LLVM types from argument values when inferredTypeArgs unavailable
        // (happens when reduce is called inside a monomorphized body from a module compiled
        // without full import resolution).
        if (!elemLlvm) {
            auto lookupElemType = [&](llvm::Value* v) -> llvm::Type* {
                auto it = arrayMetadata_.find(v);
                if (it != arrayMetadata_.end()) return it->second.elementType;
                if (auto* li = llvm::dyn_cast<llvm::LoadInst>(v)) {
                    auto it2 = arrayMetadata_.find(li->getPointerOperand());
                    if (it2 != arrayMetadata_.end()) return it2->second.elementType;
                }
                return nullptr;
            };
            elemLlvm = lookupElemType(args[0]);
            if (!elemLlvm) elemLlvm = llvm::PointerType::get(context_, 0);
        }
        if (!retLlvm) retLlvm = args[1]->getType();
        if (!elemLlvm || !retLlvm) return nullptr;
        auto [basePtr, lenVal] = getArrayBaseAndLength(args[0]);
        llvm::Value* acc = args[1];
        llvm::Value* closure = args[2];
        llvm::BasicBlock* loopCond = llvm::BasicBlock::Create(context_, "reduce_cond", currentFunction_);
        llvm::BasicBlock* loopBody = llvm::BasicBlock::Create(context_, "reduce_body", currentFunction_);
        llvm::BasicBlock* loopEnd = llvm::BasicBlock::Create(context_, "reduce_end", currentFunction_);
        llvm::Value* baseTyped = builder_->CreateBitCast(basePtr, llvm::PointerType::get(context_, 0), "base");
        llvm::BasicBlock* reduceEntry = builder_->GetInsertBlock();
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopCond);
        llvm::PHINode* iPhi = builder_->CreatePHI(i64, 2, "i");
        llvm::PHINode* accPhi = builder_->CreatePHI(retLlvm, 2, "acc");
        iPhi->addIncoming(builder_->getInt64(0), reduceEntry);
        accPhi->addIncoming(acc, reduceEntry);
        llvm::Value* cmp = builder_->CreateICmpSLT(iPhi, lenVal, "cmp");
        builder_->CreateCondBr(cmp, loopBody, loopEnd);
        builder_->SetInsertPoint(loopBody);
        llvm::Value* elemPtr = builder_->CreateGEP(elemLlvm, baseTyped, iPhi, "elem_ptr");
        llvm::Value* cur = builder_->CreateLoad(elemLlvm, elemPtr, "cur");
        std::vector<llvm::Value*> closureArgs = {accPhi, cur};
        llvm::Value* newAcc = invokeClosure(closure, closureArgs, retLlvm);
        if (!newAcc) return nullptr;
        llvm::Value* iNext = builder_->CreateAdd(iPhi, builder_->getInt64(1), "i_next");
        llvm::BasicBlock* loopBack = builder_->GetInsertBlock();
        iPhi->addIncoming(iNext, loopBack);
        accPhi->addIncoming(newAcc, loopBack);
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopEnd);
        return accPhi;
    }

    // reduceRight<T,U>(a, init, f: (cur:T, acc:U)->U) -> U  (foldRight)
    if (funcName == "reduceRight" && args.size() == 3) {
        const auto& redInferred = expr->getInferredTypeArgs();
        std::unique_ptr<ast::Type> substElemStorageR, substRetStorageR;
        llvm::Type* elemLlvm = nullptr;
        llvm::Type* retLlvm = nullptr;
        if (redInferred.size() >= 2 && redInferred[0] && redInferred[1]) {
            ast::Type* elemType = redInferred[0].get();
            ast::Type* retType = redInferred[1].get();
            if (currentTypeSubst_) {
                substElemStorageR = substituteType(elemType, *currentTypeSubst_);
                if (substElemStorageR) elemType = substElemStorageR.get();
                substRetStorageR = substituteType(retType, *currentTypeSubst_);
                if (substRetStorageR) retType = substRetStorageR.get();
            }
            elemLlvm = convertType(elemType);
            retLlvm = convertType(retType);
        }
        if (!elemLlvm) {
            auto lookupElemTypeR = [&](llvm::Value* v) -> llvm::Type* {
                auto it = arrayMetadata_.find(v);
                if (it != arrayMetadata_.end()) return it->second.elementType;
                if (auto* li = llvm::dyn_cast<llvm::LoadInst>(v)) {
                    auto it2 = arrayMetadata_.find(li->getPointerOperand());
                    if (it2 != arrayMetadata_.end()) return it2->second.elementType;
                }
                return nullptr;
            };
            elemLlvm = lookupElemTypeR(args[0]);
            if (!elemLlvm) elemLlvm = llvm::PointerType::get(context_, 0);
        }
        if (!retLlvm) retLlvm = args[1]->getType();
        if (!elemLlvm || !retLlvm) return nullptr;
        auto [basePtr, lenVal] = getArrayBaseAndLength(args[0]);
        llvm::Value* acc = args[1];
        llvm::Value* closure = args[2];
        llvm::BasicBlock* loopCond = llvm::BasicBlock::Create(context_, "reduceR_cond", currentFunction_);
        llvm::BasicBlock* loopBody = llvm::BasicBlock::Create(context_, "reduceR_body", currentFunction_);
        llvm::BasicBlock* loopEnd = llvm::BasicBlock::Create(context_, "reduceR_end", currentFunction_);
        llvm::Value* baseTyped = builder_->CreateBitCast(basePtr, llvm::PointerType::get(context_, 0), "base");
        llvm::Value* startIndex = builder_->CreateSub(lenVal, builder_->getInt64(1), "start");
        llvm::BasicBlock* reduceREntry = builder_->GetInsertBlock();
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopCond);
        llvm::PHINode* iPhi = builder_->CreatePHI(i64, 2, "i");
        llvm::PHINode* accPhi = builder_->CreatePHI(retLlvm, 2, "acc");
        iPhi->addIncoming(startIndex, reduceREntry);
        accPhi->addIncoming(acc, reduceREntry);
        llvm::Value* cmp = builder_->CreateICmpSGE(iPhi, builder_->getInt64(0), "cmp");
        builder_->CreateCondBr(cmp, loopBody, loopEnd);
        builder_->SetInsertPoint(loopBody);
        llvm::Value* elemPtr = builder_->CreateGEP(elemLlvm, baseTyped, iPhi, "elem_ptr");
        llvm::Value* cur = builder_->CreateLoad(elemLlvm, elemPtr, "cur");
        std::vector<llvm::Value*> closureArgs = {cur, accPhi};
        llvm::Value* newAcc = invokeClosure(closure, closureArgs, retLlvm);
        if (!newAcc) return nullptr;
        llvm::Value* iNext = builder_->CreateSub(iPhi, builder_->getInt64(1), "i_prev");
        llvm::BasicBlock* loopBack = builder_->GetInsertBlock();
        iPhi->addIncoming(iNext, loopBack);
        accPhi->addIncoming(newAcc, loopBack);
        builder_->CreateBr(loopCond);
        builder_->SetInsertPoint(loopEnd);
        return accPhi;
    }

    // filter<T>(a: Array<T>, p: (item: T) -> Bool) -> Array<T>
    if (funcName == "filter" && args.size() == 2) {
        const auto& filterInferred = expr->getInferredTypeArgs();
        if (filterInferred.empty() || !filterInferred[0]) return nullptr;
        ast::Type* elemType = filterInferred[0].get();
        if (currentTypeSubst_) {
            auto sub = substituteType(elemType, *currentTypeSubst_);
            if (sub) elemType = sub.get();
        }
        llvm::Type* elemLlvm = convertType(elemType);
        llvm::Type* i1 = llvm::Type::getInt1Ty(context_);
        if (!elemLlvm) return nullptr;
        auto [basePtr, lenVal] = getArrayBaseAndLength(args[0]);
        llvm::Value* closure = args[1];
        llvm::Value* baseTyped = builder_->CreateBitCast(basePtr, llvm::PointerType::get(context_, 0), "base");
        // Pass 1: count elements where p(item) is true
        llvm::AllocaInst* countAlloca = builder_->CreateAlloca(i64, nullptr, "filter_count");
        builder_->CreateStore(builder_->getInt64(0), countAlloca);
        llvm::BasicBlock* countCond = llvm::BasicBlock::Create(context_, "filter_count_cond", currentFunction_);
        llvm::BasicBlock* countBody = llvm::BasicBlock::Create(context_, "filter_count_body", currentFunction_);
        llvm::BasicBlock* countEnd = llvm::BasicBlock::Create(context_, "filter_count_end", currentFunction_);
        llvm::BasicBlock* countEntry = builder_->GetInsertBlock();
        builder_->CreateBr(countCond);
        builder_->SetInsertPoint(countCond);
        llvm::PHINode* iCountPhi = builder_->CreatePHI(i64, 2, "i_count");
        llvm::PHINode* countPhi = builder_->CreatePHI(i64, 2, "count");
        iCountPhi->addIncoming(builder_->getInt64(0), countEntry);
        countPhi->addIncoming(builder_->getInt64(0), countEntry);
        llvm::Value* cmpCount = builder_->CreateICmpSLT(iCountPhi, lenVal, "cmp_count");
        builder_->CreateCondBr(cmpCount, countBody, countEnd);
        builder_->SetInsertPoint(countBody);
        llvm::Value* itemPtr = builder_->CreateGEP(elemLlvm, baseTyped, iCountPhi, "item_ptr");
        llvm::Value* item = builder_->CreateLoad(elemLlvm, itemPtr, "item");
        llvm::Value* pred = invokeClosure(closure, {item}, i1);
        if (!pred) return nullptr;
        llvm::Value* predExt = builder_->CreateZExt(pred, i64, "pred_ext");
        llvm::Value* newCount = builder_->CreateAdd(countPhi, predExt, "new_count");
        llvm::Value* iCountNext = builder_->CreateAdd(iCountPhi, builder_->getInt64(1), "i_count_next");
        llvm::BasicBlock* countBack = builder_->GetInsertBlock();
        iCountPhi->addIncoming(iCountNext, countBack);
        countPhi->addIncoming(newCount, countBack);
        builder_->CreateBr(countCond);
        builder_->SetInsertPoint(countEnd);
        builder_->CreateStore(countPhi, countAlloca);
        // Allocate result array of size countPhi
        llvm::AllocaInst* resultAlloca = builder_->CreateAlloca(elemLlvm, countPhi, "filter_result");
        // Pass 2: fill result with elements where p(item) is true
        llvm::AllocaInst* nextAlloca = builder_->CreateAlloca(i64, nullptr, "filter_next");
        builder_->CreateStore(builder_->getInt64(0), nextAlloca);
        llvm::BasicBlock* fillCond = llvm::BasicBlock::Create(context_, "filter_fill_cond", currentFunction_);
        llvm::BasicBlock* fillBody = llvm::BasicBlock::Create(context_, "filter_fill_body", currentFunction_);
        llvm::BasicBlock* fillEnd = llvm::BasicBlock::Create(context_, "filter_fill_end", currentFunction_);
        llvm::BasicBlock* fillEntry = builder_->GetInsertBlock();
        builder_->CreateBr(fillCond);
        builder_->SetInsertPoint(fillCond);
        llvm::PHINode* iFillPhi = builder_->CreatePHI(i64, 2, "i_fill");
        iFillPhi->addIncoming(builder_->getInt64(0), fillEntry);
        llvm::Value* cmpFill = builder_->CreateICmpSLT(iFillPhi, lenVal, "cmp_fill");
        builder_->CreateCondBr(cmpFill, fillBody, fillEnd);
        builder_->SetInsertPoint(fillBody);
        llvm::Value* itemPtr2 = builder_->CreateGEP(elemLlvm, baseTyped, iFillPhi, "item_ptr2");
        llvm::Value* item2 = builder_->CreateLoad(elemLlvm, itemPtr2, "item2");
        llvm::Value* pred2 = invokeClosure(closure, {item2}, i1);
        if (!pred2) return nullptr;
        llvm::BasicBlock* storeBB = llvm::BasicBlock::Create(context_, "filter_store", currentFunction_);
        llvm::BasicBlock* skipBB = llvm::BasicBlock::Create(context_, "filter_skip", currentFunction_);
        builder_->CreateCondBr(pred2, storeBB, skipBB);
        builder_->SetInsertPoint(storeBB);
        llvm::Value* nextVal = builder_->CreateLoad(i64, nextAlloca, "next");
        llvm::Value* dstPtr = builder_->CreateGEP(elemLlvm, resultAlloca, nextVal, "dst_ptr");
        builder_->CreateStore(item2, dstPtr);
        builder_->CreateStore(builder_->CreateAdd(nextVal, builder_->getInt64(1), "next_inc"), nextAlloca);
        builder_->CreateBr(skipBB);
        builder_->SetInsertPoint(skipBB);
        llvm::Value* iFillNext = builder_->CreateAdd(iFillPhi, builder_->getInt64(1), "i_fill_next");
        iFillPhi->addIncoming(iFillNext, skipBB);
        builder_->CreateBr(fillCond);
        builder_->SetInsertPoint(fillEnd);
        ArrayMetadata meta;
        meta.elementType = elemLlvm;
        meta.size = 0;
        meta.alloca = resultAlloca;
        meta.lengthAlloca = countAlloca;
        arrayMetadata_[resultAlloca] = meta;
        arrayMetadata_[builder_->CreateBitCast(resultAlloca, i8ptr)] = meta;
        return builder_->CreateBitCast(resultAlloca, i8ptr, "filter_arr");
    }

    // bindInteraction(m, f) — extract funcptr/envptr from closure, call first_interaction_bind
    if (funcName == "bindInteraction" && args.size() == 2) {
        llvm::Value* m = args[0];
        llvm::Value* closure = args[1];
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
        // Extract funcptr (slot 0) and envptr (slot 1) from closure struct
        llvm::StructType* closureTy = llvm::StructType::get(context_, {ptrTy, ptrTy});
        llvm::Value* closurePtr = builder_->CreateBitCast(closure, ptrTy, "bind_clos");
        llvm::Value* fpSlot = builder_->CreateStructGEP(closureTy, closurePtr, 0, "bind_fp_slot");
        llvm::Value* funcptr = builder_->CreateLoad(ptrTy, fpSlot, "bind_fp");
        llvm::Value* epSlot = builder_->CreateStructGEP(closureTy, closurePtr, 1, "bind_ep_slot");
        llvm::Value* envptr = builder_->CreateLoad(ptrTy, epSlot, "bind_ep");
        // Call first_interaction_bind(m, funcptr, envptr)
        llvm::FunctionType* bindFTy = llvm::FunctionType::get(ptrTy, {ptrTy, ptrTy, ptrTy}, false);
        llvm::Function* bindFn = module_->getFunction("first_interaction_bind");
        if (!bindFn)
            bindFn = llvm::Function::Create(bindFTy, llvm::Function::ExternalLinkage,
                                            "first_interaction_bind", module_.get());
        return builder_->CreateCall(bindFn, {m, funcptr, envptr}, "bind_node");
    }

    // withHandler(handler, body) — Phase 2 effect handler injection.
    // 1. Build a HandlerEntry array in the IR from the handler record's metadata.
    // 2. Extract funcptr+envptr from body closure.
    // 3. Call first_with_handler(entries, op_count, body_funcptr, body_envptr).
    if (funcName == "withHandler" && expr->getArgs().size() == 2) {
        llvm::Type* ptrTy  = llvm::PointerType::get(context_, 0);
        llvm::Type* i32Ty  = llvm::Type::getInt32Ty(context_);
        llvm::Type* i64Ty  = llvm::Type::getInt64Ty(context_);
        llvm::Value* handlerVal = args[0]; // record pointer {closure0, closure1, ...}
        llvm::Value* bodyVal    = args[1]; // closure pointer {funcptr, envptr}

        // Determine effect name from the inferred type arg set by the type checker.
        std::string effectName;
        const auto& typeArgs = expr->getInferredTypeArgs();
        if (!typeArgs.empty() && typeArgs[0]) {
            if (auto* g = dynamic_cast<ast::GenericType*>(typeArgs[0].get()))
                effectName = g->getName();
        }

        // Find ordered op names for this effect.
        std::vector<std::string> opNames;
        auto eit = effectDecls_.find(effectName);
        if (eit != effectDecls_.end()) {
            opNames = eit->second;
        } else if (handlerVal) {
            // Fallback: use metadata from a record literal evaluated in this scope
            auto mit = recordMetadata_.find(handlerVal);
            if (mit != recordMetadata_.end())
                opNames = mit->second.fieldNames;
        }

        int32_t opCount = static_cast<int32_t>(opNames.size());

        // Build HandlerEntry struct type: { i8* opName, ptr closurePtr }
        // In the IR we lay this out as [opCount x { ptr, ptr }] on the stack.
        llvm::StructType* entryTy = llvm::StructType::get(context_, {ptrTy, ptrTy});

        // Stack-allocate the entries array.
        llvm::Value* entriesAlloca = builder_->CreateAlloca(
            llvm::ArrayType::get(entryTy, opCount), nullptr, "handler_entries");

        // The handler record stores closure pointers (one per op, in op-name order).
        // Build a struct type with opCount ptr fields to GEP into it.
        std::vector<llvm::Type*> recFieldTys(opCount, ptrTy);
        llvm::StructType* recTy = llvm::StructType::get(context_, recFieldTys);

        for (int32_t i = 0; i < opCount; ++i) {
            // Create global string constant for op name.
            std::string opName = i < (int32_t)opNames.size() ? opNames[i] : ("op" + std::to_string(i));
            llvm::Constant* opNameConst = llvm::ConstantDataArray::getString(context_, opName);
            llvm::GlobalVariable* opNameGv = new llvm::GlobalVariable(
                *module_, opNameConst->getType(), /*isConst=*/true,
                llvm::GlobalValue::PrivateLinkage, opNameConst, ".op." + opName);
            opNameGv->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);
            llvm::Value* opNamePtr = builder_->CreateBitCast(opNameGv, ptrTy, "opname");

            // Get the i-th closure pointer from the handler record.
            llvm::Value* closureFieldPtr = builder_->CreateStructGEP(recTy, handlerVal, i, "clos.field");
            llvm::Value* closurePtr      = builder_->CreateLoad(ptrTy, closureFieldPtr, "clos.ptr");

            // Store into entries[i].opName and entries[i].closurePtr.
            llvm::Value* entryPtr = builder_->CreateConstGEP2_32(
                llvm::ArrayType::get(entryTy, opCount), entriesAlloca, 0, i, "entry");
            llvm::Value* nameSlot = builder_->CreateStructGEP(entryTy, entryPtr, 0, "entry.name");
            builder_->CreateStore(opNamePtr, nameSlot);
            llvm::Value* closSlot = builder_->CreateStructGEP(entryTy, entryPtr, 1, "entry.clos");
            builder_->CreateStore(closurePtr, closSlot);
        }

        // Flatten entries pointer to ptr.
        llvm::Value* entriesPtr = builder_->CreateBitCast(entriesAlloca, ptrTy, "entries.ptr");

        // Extract funcptr and envptr from body closure.
        llvm::StructType* closTy = llvm::StructType::get(context_, {ptrTy, ptrTy});
        llvm::Value* fpSlot  = builder_->CreateStructGEP(closTy, bodyVal, 0, "body.fp.slot");
        llvm::Value* bodyFp  = builder_->CreateLoad(ptrTy, fpSlot, "body.fp");
        llvm::Value* epSlot  = builder_->CreateStructGEP(closTy, bodyVal, 1, "body.ep.slot");
        llvm::Value* bodyEp  = builder_->CreateLoad(ptrTy, epSlot, "body.ep");

        // Call first_with_handler(entries, op_count, body_funcptr, body_envptr) -> ptr
        llvm::FunctionType* whFTy = llvm::FunctionType::get(ptrTy, {ptrTy, i32Ty, ptrTy, ptrTy}, false);
        llvm::Function* whFn = module_->getFunction("first_with_handler");
        if (!whFn)
            whFn = llvm::Function::Create(whFTy, llvm::Function::ExternalLinkage,
                                           "first_with_handler", module_.get());
        llvm::Value* opCountVal = llvm::ConstantInt::get(i32Ty, opCount);
        (void)i64Ty;
        return builder_->CreateCall(whFn, {entriesPtr, opCountVal, bodyFp, bodyEp}, "with_handler");
    }

    // toString(x) dispatch: rewrite to type-specific function or identity (String)
    if (funcName == "toString" && args.size() == 1) {
        const auto& inferred = expr->getInferredTypeArgs();
        if (!inferred.empty() && inferred[0]) {
            ast::Type* argType = inferred[0].get();
            if (currentTypeSubst_) {
                auto sub = substituteType(argType, *currentTypeSubst_);
                if (sub) argType = sub.get();
            }
            if (auto* prim = dynamic_cast<ast::PrimitiveType*>(argType)) {
                switch (prim->getKind()) {
                    case ast::PrimitiveType::Kind::Int:    funcName = "intToString"; break;
                    case ast::PrimitiveType::Kind::Float: funcName = "floatToString"; break;
                    case ast::PrimitiveType::Kind::Bool:  funcName = "boolToString"; break;
                    case ast::PrimitiveType::Kind::String: return args[0];  // identity
                    case ast::PrimitiveType::Kind::Char:  funcName = "charToString"; break;
                    case ast::PrimitiveType::Kind::Unit:  funcName = "unitToString"; break;
                    case ast::PrimitiveType::Kind::ArrayBuf: funcName = "arrayBufToString"; break;
                    default: break;
                }
            } else if (auto* gen = dynamic_cast<ast::GenericType*>(argType)) {
                funcName = "toString_" + gen->getName();
            } else if (auto* rec = dynamic_cast<ast::RecordType*>(argType)) {
                // Inferred type may be RecordType (e.g. for let p: Point = {...}); find nominal type name
                for (const auto& [name, declType] : typeDeclsMap_) {
                    auto* declRec = dynamic_cast<ast::RecordType*>(declType);
                    if (!declRec || declRec->getFields().size() != rec->getFields().size()) continue;
                    bool match = true;
                    for (size_t i = 0; i < rec->getFields().size(); ++i) {
                        if (rec->getFields()[i]->getName() != declRec->getFields()[i]->getName()) {
                            match = false;
                            break;
                        }
                    }
                    if (match) {
                        funcName = "toString_" + name;
                        break;
                    }
                }
            }
        }
    }

    return evaluateCallWithValues(funcName, args, &expr->getInferredTypeArgs(), &expr->getArgs(), expr->getLocation(), tailCall);
}

void IRGenerator::generateStatement(ast::Stmt* stmt) {
    if (!stmt) {
        return;
    }
    
    if (auto* varDecl = dynamic_cast<ast::VariableDecl*>(stmt)) {
        generateVariableDecl(varDecl);
    } else if (auto* returnStmt = dynamic_cast<ast::ReturnStmt*>(stmt)) {
        generateReturnStmt(returnStmt);
    } else if (auto* exprStmt = dynamic_cast<ast::ExprStmt*>(stmt)) {
        generateExprStmt(exprStmt);
    } else if (auto* ifStmt = dynamic_cast<ast::IfStmt*>(stmt)) {
        generateIfStmt(ifStmt);
    } else if (auto* assignStmt = dynamic_cast<ast::AssignmentStmt*>(stmt)) {
        generateAssignmentStmt(assignStmt);
    } else if (auto* forInStmt = dynamic_cast<ast::ForInStmt*>(stmt)) {
        generateForInStmt(forInStmt);
    } else if (auto* selectStmt = dynamic_cast<ast::SelectStmt*>(stmt)) {
        generateSelectStmt(selectStmt);
    } else if (auto* loopStmt = dynamic_cast<ast::LoopStmt*>(stmt)) {
        generateLoopStmt(loopStmt);
    } else if (auto* breakStmt = dynamic_cast<ast::BreakStmt*>(stmt)) {
        generateBreakStmt(breakStmt);
    } else if (auto* sigmaDestruct = dynamic_cast<ast::SigmaDestructStmt*>(stmt)) {
        generateSigmaDestructStmt(sigmaDestruct);
    }
}

void IRGenerator::generateSigmaDestructStmt(ast::SigmaDestructStmt* stmt) {
    llvm::Value* pairVal = evaluateExpr(stmt->getInitializer());
    if (!pairVal || !pairVal->getType()->isAggregateType()) return;
    // The pair is a struct { A; B }; extract each field via ExtractValue.
    llvm::Value* fstVal = builder_->CreateExtractValue(pairVal, {0u}, "sigma.fst");
    llvm::Value* sndVal = builder_->CreateExtractValue(pairVal, {1u}, "sigma.snd");
    llvm::AllocaInst* fstAlloca = builder_->CreateAlloca(
        fstVal->getType(), nullptr, stmt->getFstName());
    builder_->CreateStore(fstVal, fstAlloca);
    setVariable(stmt->getFstName(), fstAlloca, fstVal->getType());
    llvm::AllocaInst* sndAlloca = builder_->CreateAlloca(
        sndVal->getType(), nullptr, stmt->getSndName());
    builder_->CreateStore(sndVal, sndAlloca);
    setVariable(stmt->getSndName(), sndAlloca, sndVal->getType());
}

void IRGenerator::generateVariableDecl(ast::VariableDecl* stmt) {
    // Register decl so lazy record metadata can resolve type from annotation when this var is used
    currentFunctionVarDecls_[stmt->getName()] = stmt;
    // Evaluate initializer expression (if present)
    llvm::Value* initValue = nullptr;
    if (stmt->getInitializer()) {
        initValue = evaluateExpr(stmt->getInitializer());
        if (!initValue) {
            errorReporter_.error(
                stmt->getLocation(),
                "Failed to evaluate variable initializer"
            );
            return;
        }
    } else {
        // No initializer - use default value based on type
        // This is mainly for mutable variables that can be assigned later
        if (stmt->getType()) {
            llvm::Type* varType = convertType(stmt->getType());
            if (varType) {
                if (varType->isIntegerTy(64)) {
                    initValue = llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
                } else if (varType->isDoubleTy()) {
                    initValue = llvm::ConstantFP::get(context_, llvm::APFloat(0.0));
                } else if (varType->isIntegerTy(1)) {
                    initValue = llvm::ConstantInt::get(context_, llvm::APInt(1, 0));
                } else {
                    errorReporter_.error(
                        stmt->getLocation(),
                        "Variable declaration missing initializer"
                    );
                    return;
                }
            } else {
                errorReporter_.error(
                    stmt->getLocation(),
                    "Variable declaration missing initializer and type"
                );
                return;
            }
        } else {
            errorReporter_.error(
                stmt->getLocation(),
                "Variable declaration missing initializer"
            );
            return;
        }
    }
    
    // Allocate space for variable (alloca instruction)
    llvm::Type* varType = initValue->getType();
    llvm::AllocaInst* alloca = builder_->CreateAlloca(varType, nullptr, stmt->getName());
    
    // Store initial value
    builder_->CreateStore(initValue, alloca);
    
    // Register variable in symbol table (store the alloca, not the value)
    // When accessing, we'll load from the alloca
    // Track the type explicitly for proper loading with opaque pointers
    setVariable(stmt->getName(), alloca, varType);

    // Track closure variables so call sites can invoke them correctly
    if (stmt->getInitializer() && dynamic_cast<ast::LambdaExpr*>(stmt->getInitializer())) {
        closureVarNames_.insert(stmt->getName());
    }

    // If this is an array variable, preserve metadata so indexing via this variable
    // can find the original array storage. Key by variable's alloca; keep metadata.alloca
    // as the original array alloca (do not overwrite with variable's alloca).
    auto arrayIt = arrayMetadata_.find(initValue);
    if (arrayIt == arrayMetadata_.end() && initValue->getType()->isPointerTy()) {
        if (llvm::LoadInst* loadInst = llvm::dyn_cast<llvm::LoadInst>(initValue))
            arrayIt = arrayMetadata_.find(loadInst->getPointerOperand());
    }
    if (arrayIt != arrayMetadata_.end()) {
        ArrayMetadata metadata = arrayIt->second;
        arrayMetadata_[alloca] = metadata;
        arrayMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), stmt->getName() + "_arrcast")] = metadata;
    } else if (initValue->getType()->isPointerTy()) {
        // Variable holds array from a call (or other source) with no metadata yet.
        // Create synthetic metadata: length from first_array_length(ptr, 0) so arrayLength/indexing work.
        ast::Type* varAstType = stmt->getType();
        ast::Type* elemAstType = nullptr;
        // Helper: extract element type from Array<T> or Vec<T,n> AST type.
        auto extractArrayElem = [](ast::Type* t) -> ast::Type* {
            if (!t) return nullptr;
            if (auto* at = dynamic_cast<ast::ArrayType*>(t))
                return at->getElementType();
            if (auto* pt = dynamic_cast<ast::ParameterizedType*>(t)) {
                bool isArr = pt->getBaseName() == "Array" || pt->getBaseName() == "Vec";
                if (isArr && !pt->getTypeArgs().empty())
                    return pt->getTypeArgs()[0].get();
            }
            return nullptr;
        };
        if (varAstType)
            elemAstType = extractArrayElem(varAstType);
        // No type annotation: infer from call return type.
        // Also search module-resolver loaded modules (e.g. Vec.vecConcat).
        if (!elemAstType) {
            if (auto* callExpr = dynamic_cast<ast::FunctionCallExpr*>(stmt->getInitializer())) {
                const std::string& calleeName = callExpr->getName();
                // 1. Current program
                if (currentProgram_) {
                    for (const auto& f : currentProgram_->getFunctions()) {
                        if (f && f->getName() == calleeName && f->getReturnType()) {
                            elemAstType = extractArrayElem(f->getReturnType());
                            break;
                        }
                    }
                }
                // 2. Loaded modules (e.g. Vec.first's vecConcat)
                if (!elemAstType && moduleResolver_) {
                    for (const auto& modName : moduleResolver_->getLoadedModuleNames()) {
                        if (auto* astFunc = moduleResolver_->getFunction(modName, calleeName)) {
                            if (astFunc->getReturnType()) {
                                elemAstType = extractArrayElem(astFunc->getReturnType());
                                // For Vec<T,n> with generic T, resolve T from call's inferred type args
                                if (elemAstType && callExpr->getInferredTypeArgs().size() >= 1) {
                                    if (dynamic_cast<ast::GenericType*>(elemAstType))
                                        elemAstType = callExpr->getInferredTypeArgs()[0].get();
                                }
                            }
                            break;
                        }
                    }
                }
            }
        }
        if (elemAstType) {
            llvm::Type* elemLlvm = convertType(elemAstType);
            if (elemLlvm) {
                llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
                llvm::Function* flen = module_->getFunction("first_array_length");
                if (!flen)
                    flen = llvm::Function::Create(llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                        llvm::Function::ExternalLinkage, "first_array_length", module_.get());
                llvm::AllocaInst* lenAlloca = builder_->CreateAlloca(i64, nullptr, stmt->getName() + "_len");
                llvm::Value* lenVal = builder_->CreateCall(flen, {initValue, builder_->getInt64(0)}, "arrlen");
                builder_->CreateStore(lenVal, lenAlloca);
                ArrayMetadata meta;
                meta.elementType = elemLlvm;
                meta.size = 0;
                meta.alloca = nullptr;
                meta.lengthAlloca = lenAlloca;
                arrayMetadata_[alloca] = meta;
                arrayMetadata_[builder_->CreateBitCast(alloca, i8ptr, stmt->getName() + "_arrcast")] = meta;
            }
        }
    }
    
    // If this is a record variable, preserve metadata so field access and match find the struct.
    // Key by variable's alloca; keep metadata.alloca as the original struct alloca (initValue
    // is the record ptr from the literal, and we store that in the variable's alloca).
    auto recordIt = recordMetadata_.find(initValue);
    if (recordIt != recordMetadata_.end()) {
        RecordMetadata metadata = recordIt->second;
        recordMetadata_[alloca] = metadata;
        llvm::Value* castPtr = builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), stmt->getName() + "_ptr");
        recordMetadata_[castPtr] = metadata;
    } else {
        // Register record metadata from variable's type annotation when it holds a pointer
        // (e.g. from function return or when initValue was not a record literal).
        ast::Type* varAstType = stmt->getType();
        ast::RecordType* recType = nullptr;
        if (varAstType) {
            if (auto* rt = dynamic_cast<ast::RecordType*>(varAstType)) recType = rt;
            else if (auto* gen = dynamic_cast<ast::GenericType*>(varAstType)) {
                auto it = typeDeclsMap_.find(gen->getName());
                if (it != typeDeclsMap_.end() && it->second)
                    recType = dynamic_cast<ast::RecordType*>(it->second);
            }
        }
        if (recType) {
            llvm::Type* structTy = convertRecordType(recType);
            llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
            if (st) {
                RecordMetadata meta;
                meta.structType = st;
                meta.alloca = alloca;
                for (const auto& f : recType->getFields())
                    meta.fieldNames.push_back(f->getName());
                recordMetadata_[alloca] = meta;
                llvm::Value* castPtr = builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), stmt->getName() + "_ptr");
                recordMetadata_[castPtr] = meta;
            }
        }
    }
}

void IRGenerator::generateReturnStmt(ast::ReturnStmt* stmt) {
    ast::Expr* returnExpr = stmt->getValue();
    if (returnExpr) {
        // Phase 6.2: Tail call optimization - emit tail call when return value is a direct call
        llvm::Value* returnValue = nullptr;
        if (auto* callExpr = dynamic_cast<ast::FunctionCallExpr*>(returnExpr)) {
            returnValue = evaluateFunctionCall(callExpr, /*tailCall=*/ true);
            // If tail path returned null (e.g. constructor "Cons" not in map), try normal eval (ConstructorExpr path)
            if (!returnValue && getConstructorIndex(callExpr->getName()).first)
                returnValue = evaluateExpr(returnExpr);
        } else {
            // Mark tail context so calls inside match/if/block (e.g. case => f()) are emitted as tail calls
            bool savedTailContext = inTailContext_;
            inTailContext_ = true;
            returnValue = evaluateExpr(returnExpr);
            inTailContext_ = savedTailContext;
        }
        if (returnValue) {
            // If this function returns Array<T> by pointer and we're about to return
            // a stack-backed literal (metadata.alloca != nullptr, size > 0, no lengthAlloca),
            // copy it to a heap array that follows the runtime header convention
            // [magic:int64][len:int64][data...]. This ensures callers using
            // first_array_length(ptr, 0) see the correct length (e.g. rangeToArray base case).
            if (currentFunctionDecl_ && currentFunctionDecl_->getReturnType()) {
                ast::Type* retAstType = currentFunctionDecl_->getReturnType();
                ast::Type* elemAstType = nullptr;
                if (auto* at = dynamic_cast<ast::ArrayType*>(retAstType)) {
                    elemAstType = at->getElementType();
                } else if (auto* pt = dynamic_cast<ast::ParameterizedType*>(retAstType)) {
                    if (pt->getBaseName() == "Array" && pt->getTypeArgs().size() == 1 && pt->getTypeArgs()[0]) {
                        elemAstType = pt->getTypeArgs()[0].get();
                    }
                }
                if (elemAstType && returnValue->getType()->isPointerTy()) {
                    // Find array metadata for the value we are returning.
                    auto arrIt = arrayMetadata_.find(returnValue);
                    if (arrIt == arrayMetadata_.end()) {
                        if (auto* loadInst = llvm::dyn_cast<llvm::LoadInst>(returnValue)) {
                            arrIt = arrayMetadata_.find(loadInst->getPointerOperand());
                        }
                    }
                    if (arrIt != arrayMetadata_.end()) {
                        ArrayMetadata meta = arrIt->second;
                        // Only rewrite when we know this is a stack array with a fixed length.
                        if (meta.alloca && meta.size > 0 && !meta.lengthAlloca) {
                            llvm::Type* elemTy = meta.elementType ? meta.elementType : convertType(elemAstType);
                            if (elemTy) {
                                const llvm::DataLayout& DL = module_->getDataLayout();
                                llvm::Type* i64Ty = llvm::Type::getInt64Ty(context_);
                                llvm::Type* i8Ty = llvm::Type::getInt8Ty(context_);
                                llvm::Type* i8PtrTy = llvm::PointerType::get(context_, 0);

                                uint64_t elemSize = DL.getTypeAllocSize(elemTy);
                                int64_t lenConst = static_cast<int64_t>(meta.size);
                                uint64_t totalBytes =
                                    static_cast<uint64_t>(lenConst) * elemSize + sizeof(int64_t) * 2;

                                llvm::Function* firstAlloc = getOrCreateFirstAlloc();
                                llvm::Value* bytesVal =
                                    llvm::ConstantInt::get(i64Ty, static_cast<uint64_t>(totalBytes));
                                llvm::Value* rawPtr =
                                    builder_->CreateCall(firstAlloc, {bytesVal}, "ret_arr_heap");

                                // Write header [magic][len]
                                llvm::Value* baseI8 =
                                    builder_->CreateBitCast(rawPtr, i8PtrTy, "ret_arr_base_i8");
                                llvm::Value* hdrPtr =
                                    builder_->CreateBitCast(baseI8,
                                                            llvm::PointerType::get(context_, 0),
                                                            "ret_arr_hdr");
                                llvm::Value* magicPtr = hdrPtr;
                                llvm::Value* lenPtr =
                                    builder_->CreateGEP(i64Ty, hdrPtr,
                                                        llvm::ConstantInt::get(i64Ty, 1),
                                                        "ret_arr_len_ptr");
                                builder_->CreateStore(
                                    llvm::ConstantInt::get(i64Ty,
                                                           static_cast<uint64_t>(kFirstArrayMagic)),
                                    magicPtr);
                                builder_->CreateStore(
                                    llvm::ConstantInt::get(i64Ty,
                                                           static_cast<uint64_t>(lenConst)),
                                    lenPtr);

                                // Data pointer is after the 16-byte header.
                                llvm::Value* dataI8 =
                                    builder_->CreateGEP(i8Ty, baseI8,
                                                        llvm::ConstantInt::get(i64Ty,
                                                                                sizeof(int64_t) * 2),
                                                        "ret_arr_data_i8");
                                llvm::Value* dataPtr =
                                    builder_->CreateBitCast(dataI8,
                                                            llvm::PointerType::get(context_, 0),
                                                            "ret_arr_data");

                                // Copy elements from stack array alloca to heap buffer.
                                llvm::ArrayType* arrayTy =
                                    llvm::ArrayType::get(elemTy, meta.size);
                                for (size_t i = 0; i < meta.size; ++i) {
                                    llvm::Value* idxVal =
                                        llvm::ConstantInt::get(i64Ty,
                                                               static_cast<uint64_t>(i));
                                    llvm::Value* srcPtr =
                                        builder_->CreateGEP(arrayTy, meta.alloca,
                                                            {builder_->getInt64(0), idxVal},
                                                            "ret_arr_src");
                                    llvm::Value* val =
                                        builder_->CreateLoad(elemTy, srcPtr, "ret_arr_val");
                                    llvm::Value* dstPtr =
                                        builder_->CreateGEP(elemTy, dataPtr, idxVal,
                                                            "ret_arr_dst");
                                    builder_->CreateStore(val, dstPtr);
                                }

                                // Track heap-array metadata for callers (length via lengthAlloca).
                                llvm::AllocaInst* lenAlloca =
                                    builder_->CreateAlloca(i64Ty, nullptr, "ret_arr_len_slot");
                                builder_->CreateStore(
                                    llvm::ConstantInt::get(i64Ty,
                                                           static_cast<uint64_t>(lenConst)),
                                    lenAlloca);

                                ArrayMetadata heapMeta;
                                heapMeta.elementType = elemTy;
                                heapMeta.size = 0;
                                heapMeta.alloca = nullptr;
                                heapMeta.lengthAlloca = lenAlloca;

                                arrayMetadata_[dataPtr] = heapMeta;
                                arrayMetadata_[builder_->CreateBitCast(
                                                   dataPtr, i8PtrTy, "ret_arr_cast")] = heapMeta;

                                // Return the heap pointer instead of the stack-backed one.
                                returnValue = dataPtr;
                            }
                        }
                    }
                }
            }
            // Coerce return value type to match function's LLVM return type (e.g. EqType i64 → Bool i1)
            if (currentFunction_) {
                llvm::Type* expectedRetTy = currentFunction_->getReturnType();
                llvm::Type* actualTy = returnValue->getType();
                if (expectedRetTy && actualTy != expectedRetTy) {
                    if (expectedRetTy->isIntegerTy(1) && actualTy->isIntegerTy(64)) {
                        // EqType (i64) returned where Bool (i1) expected: trunc
                        returnValue = builder_->CreateTrunc(returnValue, expectedRetTy, "eq2bool");
                    } else if (expectedRetTy->isIntegerTy(64) && actualTy->isIntegerTy(1)) {
                        // Bool (i1) returned where i64 expected: zext
                        returnValue = builder_->CreateZExt(returnValue, expectedRetTy, "bool2i64");
                    } else if (expectedRetTy->isPointerTy() && actualTy->isIntegerTy(64)) {
                        // i64 returned where ptr expected (e.g. match PHI chose i64 for ADT arm)
                        returnValue = builder_->CreateIntToPtr(returnValue, expectedRetTy, "i64toptr");
                    } else if (expectedRetTy->isIntegerTy(64) && actualTy->isPointerTy()) {
                        // ptr returned where i64 expected
                        returnValue = builder_->CreatePtrToInt(returnValue, expectedRetTy, "ptrtoi64");
                    }
                }
            }
            builder_->CreateRet(returnValue);
        } else {
            errorReporter_.error(
                stmt->getLocation(),
                "Failed to evaluate return expression"
            );
        }
    } else {
        // Void return (no value); if this is the C entry point, return i32 0 instead.
        if (generatingMainEntry_) {
            builder_->CreateRet(llvm::ConstantInt::get(llvm::Type::getInt32Ty(context_), 0));
        } else {
            builder_->CreateRetVoid();
        }
    }
}

void IRGenerator::generateExprStmt(ast::ExprStmt* stmt) {
    // Evaluate expression but discard result
    evaluateExpr(stmt->getExpr());
}

void IRGenerator::visitIfStmt(ast::IfStmt* node) {
    generateIfStmt(node);
}

void IRGenerator::generateIfStmt(ast::IfStmt* stmt) {
    if (!stmt || !currentFunction_) {
        return;
    }
    
    // Evaluate condition
    llvm::Value* condValue = evaluateExpr(stmt->getCondition());
    if (!condValue) {
        return;
    }
    
    // Convert condition to boolean if needed
    llvm::Type* condType = condValue->getType();
    if (!condType->isIntegerTy(1)) {
        // Convert to boolean: compare with zero/false
        if (condType->isIntegerTy()) {
            condValue = builder_->CreateICmpNE(
                condValue,
                llvm::ConstantInt::get(condType, 0),
                "ifcond"
            );
        } else if (condType->isFloatingPointTy()) {
            condValue = builder_->CreateFCmpONE(
                condValue,
                llvm::ConstantFP::get(condType, 0.0),
                "ifcond"
            );
        } else {
            errorReporter_.error(
                stmt->getLocation(),
                "If condition must be a boolean, integer, or floating-point value"
            );
            return;
        }
    }
    
    // Get current function and basic blocks
    llvm::Function* func = currentFunction_;
    llvm::BasicBlock* thenBB = llvm::BasicBlock::Create(context_, "then", func);
    llvm::BasicBlock* elseBB = stmt->hasElse() 
        ? llvm::BasicBlock::Create(context_, "else", func)
        : nullptr;
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "ifcont", func);
    
    // Create conditional branch
    if (elseBB) {
        builder_->CreateCondBr(condValue, thenBB, elseBB);
    } else {
        builder_->CreateCondBr(condValue, thenBB, mergeBB);
    }
    
    // Generate then branch
    builder_->SetInsertPoint(thenBB);
    generateStatement(stmt->getThenBranch());
    // If then branch doesn't terminate (no return), branch to merge
    if (!bbHasTerminator(thenBB)) {
        builder_->CreateBr(mergeBB);
    }

    // Generate else branch if present
    if (elseBB) {
        builder_->SetInsertPoint(elseBB);
        generateStatement(stmt->getElseBranch());
        // If else branch doesn't terminate, branch to merge
        if (!bbHasTerminator(elseBB)) {
            builder_->CreateBr(mergeBB);
        }
    }
    
    // Set insert point to merge block
    builder_->SetInsertPoint(mergeBB);
}

llvm::Value* IRGenerator::evaluateShortCircuitAnd(ast::BinaryExpr* expr) {
    if (!expr || !currentFunction_) {
        return nullptr;
    }
    
    llvm::Function* func = currentFunction_;
    
    // Create basic blocks
    llvm::BasicBlock* rightBB = llvm::BasicBlock::Create(context_, "andright", func);
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "andmerge", func);
    
    // Evaluate left operand
    llvm::Value* left = evaluateExpr(expr->getLeft());
    if (!left) {
        return nullptr;
    }
    
    // Convert left to boolean if needed
    llvm::Type* leftType = left->getType();
    if (!leftType->isIntegerTy(1)) {
        if (leftType->isIntegerTy()) {
            left = builder_->CreateICmpNE(
                left,
                llvm::ConstantInt::get(leftType, 0),
                "andleftbool"
            );
        } else if (leftType->isFloatingPointTy()) {
            left = builder_->CreateFCmpONE(
                left,
                llvm::ConstantFP::get(leftType, 0.0),
                "andleftbool"
            );
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "Logical AND requires boolean, integer, or floating-point operands"
            );
            return nullptr;
        }
    }
    
    // Left operand evaluation may have created blocks (nested short-circuit). The conditional
    // branch below will be emitted into the *current* insertion block, not necessarily the one
    // we started in.
    llvm::BasicBlock* leftEndBB = builder_->GetInsertBlock();

    // Branch: if left is false, go to merge (result is false)
    // Otherwise, evaluate right operand
    builder_->CreateCondBr(left, rightBB, mergeBB);
    
    // Evaluate right operand
    builder_->SetInsertPoint(rightBB);
    llvm::Value* right = evaluateExpr(expr->getRight());
    if (!right) {
        return nullptr;
    }
    
    // Convert right to boolean if needed
    llvm::Type* rightType = right->getType();
    if (!rightType->isIntegerTy(1)) {
        if (rightType->isIntegerTy()) {
            right = builder_->CreateICmpNE(
                right,
                llvm::ConstantInt::get(rightType, 0),
                "andrightbool"
            );
        } else if (rightType->isFloatingPointTy()) {
            right = builder_->CreateFCmpONE(
                right,
                llvm::ConstantFP::get(rightType, 0.0),
                "andrightbool"
            );
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "Logical AND requires boolean, integer, or floating-point operands"
            );
            return nullptr;
        }
    }
    
    // Right operand evaluation may also have created blocks.
    llvm::BasicBlock* rightEndBB = builder_->GetInsertBlock();
    builder_->CreateBr(mergeBB);
    
    // Merge block: phi node selects result
    builder_->SetInsertPoint(mergeBB);
    llvm::PHINode* phi = builder_->CreatePHI(llvm::Type::getInt1Ty(context_), 2, "andtmp");
    phi->addIncoming(llvm::ConstantInt::getFalse(context_), leftEndBB);
    phi->addIncoming(right, rightEndBB);
    
    return phi;
}

llvm::Value* IRGenerator::evaluateShortCircuitOr(ast::BinaryExpr* expr) {
    if (!expr || !currentFunction_) {
        return nullptr;
    }
    
    llvm::Function* func = currentFunction_;
    
    // Create basic blocks
    llvm::BasicBlock* rightBB = llvm::BasicBlock::Create(context_, "orright", func);
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "ormerge", func);
    
    // Evaluate left operand
    llvm::Value* left = evaluateExpr(expr->getLeft());
    if (!left) {
        return nullptr;
    }
    
    // Convert left to boolean if needed
    llvm::Type* leftType = left->getType();
    if (!leftType->isIntegerTy(1)) {
        if (leftType->isIntegerTy()) {
            left = builder_->CreateICmpNE(
                left,
                llvm::ConstantInt::get(leftType, 0),
                "orleftbool"
            );
        } else if (leftType->isFloatingPointTy()) {
            left = builder_->CreateFCmpONE(
                left,
                llvm::ConstantFP::get(leftType, 0.0),
                "orleftbool"
            );
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "Logical OR requires boolean, integer, or floating-point operands"
            );
            return nullptr;
        }
    }
    
    // Left operand evaluation may have created blocks (nested short-circuit). The conditional
    // branch below will be emitted into the *current* insertion block.
    llvm::BasicBlock* leftEndBB = builder_->GetInsertBlock();

    // Branch: if left is true, go to merge (result is true)
    // Otherwise, evaluate right operand
    builder_->CreateCondBr(left, mergeBB, rightBB);
    
    // Evaluate right operand
    builder_->SetInsertPoint(rightBB);
    llvm::Value* right = evaluateExpr(expr->getRight());
    if (!right) {
        return nullptr;
    }
    
    // Convert right to boolean if needed
    llvm::Type* rightType = right->getType();
    if (!rightType->isIntegerTy(1)) {
        if (rightType->isIntegerTy()) {
            right = builder_->CreateICmpNE(
                right,
                llvm::ConstantInt::get(rightType, 0),
                "orrightbool"
            );
        } else if (rightType->isFloatingPointTy()) {
            right = builder_->CreateFCmpONE(
                right,
                llvm::ConstantFP::get(rightType, 0.0),
                "orrightbool"
            );
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "Logical OR requires boolean, integer, or floating-point operands"
            );
            return nullptr;
        }
    }
    
    // Right operand evaluation may also have created blocks.
    llvm::BasicBlock* rightEndBB = builder_->GetInsertBlock();
    builder_->CreateBr(mergeBB);
    
    // Merge block: phi node selects result
    builder_->SetInsertPoint(mergeBB);
    llvm::PHINode* phi = builder_->CreatePHI(llvm::Type::getInt1Ty(context_), 2, "ortmp");
    phi->addIncoming(left, leftEndBB);
    phi->addIncoming(right, rightEndBB);
    
    return phi;
}

void IRGenerator::visitAssignmentStmt(ast::AssignmentStmt* node) {
    generateAssignmentStmt(node);
}

llvm::Value* IRGenerator::evaluateRecordLiteral(ast::RecordLiteralExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    const auto& fields = expr->getFields();
    if (fields.empty()) {
        errorReporter_.error(
            expr->getLocation(),
            "Empty record literals require explicit type annotation"
        );
        return nullptr;
    }
    
    // Evaluate all field values
    std::vector<llvm::Value*> fieldValues;
    std::vector<llvm::Type*> fieldTypes;
    std::vector<std::string> fieldNames;
    
    for (const auto& field : fields) {
        llvm::Value* fieldValue = evaluateExpr(field.value.get());
        if (!fieldValue) {
            return nullptr;
        }
        fieldValues.push_back(fieldValue);
        fieldTypes.push_back(fieldValue->getType());
        fieldNames.push_back(field.name);
    }
    
    // Create struct type from field types
    llvm::StructType* structType = createStructTypeSafe(context_, fieldTypes);
    
    // Allocate on heap so the record can be returned from functions (stack would be dangling).
    const llvm::DataLayout& DL = module_->getDataLayout();
    uint64_t allocSize = DL.getTypeAllocSize(structType);
    llvm::Function* allocFn = getOrCreateFirstAlloc();
    llvm::Value* sizeVal = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), allocSize);
    llvm::Value* heapPtr = builder_->CreateCall(allocFn, {sizeVal}, "recheap");
    llvm::Value* structPtr = builder_->CreateBitCast(heapPtr, llvm::PointerType::get(context_, 0), "rectmp");
    
    // Store each field value
    for (size_t i = 0; i < fields.size(); ++i) {
        llvm::Value* fieldPtr = builder_->CreateStructGEP(structType, structPtr, static_cast<unsigned>(i), "recfield");
        
        // Store field value
        builder_->CreateStore(fieldValues[i], fieldPtr);
    }
    
    // Store metadata for this record
    RecordMetadata metadata;
    metadata.structType = structType;
    metadata.fieldNames = fieldNames;
    metadata.alloca = structPtr;
    
    // Return pointer to struct (cast to i8* for compatibility)
    llvm::Value* recordPtr = builder_->CreateBitCast(
        structPtr,
        llvm::PointerType::get(context_, 0),
        "recptr"
    );
    
    // Store metadata for later field access
    recordMetadata_[recordPtr] = metadata;
    recordMetadata_[structPtr] = metadata;
    
    return recordPtr;
}

llvm::Value* IRGenerator::evaluateFieldAccess(ast::FieldAccessExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    // Evaluate record expression
    llvm::Value* recordValue = evaluateExpr(expr->getRecord());
    if (!recordValue) {
        return nullptr;
    }
    if (llvm::isa<llvm::ConstantPointerNull>(recordValue)) {
        errorReporter_.error(expr->getLocation(), "Field access on null value");
        return nullptr;
    }

    const std::string& fieldName = expr->getFieldName();
    
    // Look up record metadata
    auto it = recordMetadata_.find(recordValue);
    bool recordIsIndirect = false;  // true when variable holds pointer to record (e.g. ADT payload)
    
    // If not found, try the variable that corresponds to the base (when base is a variable)
    if (it == recordMetadata_.end()) {
        if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(expr->getRecord())) {
            llvm::AllocaInst* varAlloca = getVariable(varExpr->getName());
            if (varAlloca) {
                auto varIt = recordMetadata_.find(varAlloca);
                if (varIt != recordMetadata_.end()) {
                    it = varIt;
                    recordIsIndirect = true;
                }
            }
        }
    }
    // Fallback: any local with record metadata (for non-variable base, e.g. function call)
    if (it == recordMetadata_.end()) {
        for (const auto& varPair : localVars_) {
            llvm::Value* varAlloca = varPair.second;
            auto varIt = recordMetadata_.find(varAlloca);
            if (varIt != recordMetadata_.end()) {
                it = varIt;
                recordIsIndirect = true;
                break;
            }
        }
    }
    
    // Fallback: base is a variable but metadata was never registered (e.g. init was a function call).
    // Derive record type from the variable's declaration (current function map first, then search body/program).
    if (it == recordMetadata_.end()) {
        ast::VariableExpr* varExpr = dynamic_cast<ast::VariableExpr*>(expr->getRecord());
        ast::RecordType* recType = nullptr;
        ast::VariableDecl* vd = nullptr;
        if (varExpr) {
            auto itDecl = currentFunctionVarDecls_.find(varExpr->getName());
            if (itDecl != currentFunctionVarDecls_.end()) vd = itDecl->second;
            if (!vd && currentFunctionDecl_) vd = findVariableDeclInStatements(currentFunctionDecl_->getBody(), varExpr->getName());
            if (!vd && currentInteractionDecl_) vd = findVariableDeclInStatements(currentInteractionDecl_->getBody(), varExpr->getName());
            if (!vd && currentProgram_) {
                for (const auto& func : currentProgram_->getFunctions()) {
                    vd = findVariableDeclInStatements(func->getBody(), varExpr->getName());
                    if (vd) break;
                }
                if (!vd) {
                    for (const auto& inter : currentProgram_->getInteractions()) {
                        vd = findVariableDeclInStatements(inter->getBody(), varExpr->getName());
                        if (vd) break;
                    }
                }
            }
            if (vd && vd->getEffectiveType()) {
                ast::Type* varTy = vd->getEffectiveType();
                if (auto* rt = dynamic_cast<ast::RecordType*>(varTy)) recType = rt;
                else if (auto* gen = dynamic_cast<ast::GenericType*>(varTy)) {
                    // Walk the alias chain until we reach a RecordType
                    for (int d = 0; d < 16 && gen; ++d) {
                        auto tit = typeDeclsMap_.find(gen->getName());
                        if (tit == typeDeclsMap_.end() || !tit->second) break;
                        recType = dynamic_cast<ast::RecordType*>(tit->second);
                        if (recType) break;
                        gen = dynamic_cast<ast::GenericType*>(tit->second);
                    }
                }
            }
        }
        if (recType && recordValue->getType()->isPointerTy()) {
            llvm::Type* structTy = convertRecordType(recType);
            llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
            if (st) {
                std::vector<std::string> names;
                for (const auto& f : recType->getFields()) names.push_back(f->getName());
                size_t fieldIndex = names.size();
                for (size_t i = 0; i < names.size(); ++i) {
                    if (names[i] == fieldName) { fieldIndex = i; break; }
                }
                if (fieldIndex < names.size()) {
                    llvm::Value* typedPtr = builder_->CreateBitCast(recordValue, llvm::PointerType::get(context_, 0), "recbase");
                    llvm::Type* fieldType = st->getElementType(fieldIndex);
                    llvm::Value* fieldPtr = builder_->CreateStructGEP(st, typedPtr, static_cast<unsigned>(fieldIndex), "recfield");
                    const llvm::DataLayout& DL = module_->getDataLayout();
                    return builder_->CreateAlignedLoad(fieldType, fieldPtr, DL.getABITypeAlign(fieldType), "recfieldval");
                }
            }
        }
    }
    
    if (it == recordMetadata_.end()) {
        errorReporter_.error(
            expr->getLocation(),
            "Field access: record type information not available"
        );
        return nullptr;
    }
    
    RecordMetadata& metadata = it->second;
    llvm::StructType* structType = metadata.structType;
    const std::vector<std::string>& fieldNames = metadata.fieldNames;
    llvm::Value* recordAlloca = metadata.alloca;
    
    // Find field index by name
    size_t fieldIndex = fieldNames.size();
    for (size_t i = 0; i < fieldNames.size(); ++i) {
        if (fieldNames[i] == fieldName) {
            fieldIndex = i;
            break;
        }
    }
    
    if (fieldIndex >= fieldNames.size()) {
        // Single-constructor ADT with one field (e.g. Operator(op: String)): allow any name for the single field
        if (fieldNames.size() == 1) {
            fieldIndex = 0;
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "Field '" + fieldName + "' not found in record"
            );
            return nullptr;
        }
    }
    
    // In LLVM opaque-pointer mode, use recordAlloca or the loaded recordValue as base.
    // When recordIsIndirect, the variable holds a pointer to the record (e.g. ADT payload).
    // When metadata was found by recordValue, alloca may be null — use recordValue as base.
    llvm::Value* typedPtr = nullptr;
    if (recordIsIndirect || !recordAlloca)
        typedPtr = builder_->CreateBitCast(recordValue, llvm::PointerType::get(context_, 0), "recbase");
    else
        typedPtr = recordAlloca;
    if (!typedPtr || !structType) return nullptr;
    llvm::Type* fieldType = structType->getElementType(fieldIndex);
    if (llvm::isa<llvm::ConstantPointerNull>(typedPtr)) {
        // Avoid GEP(null) which can crash in LLVM; return null/undef so compilation continues
        if (fieldType->isPointerTy())
            return llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(fieldType));
        return llvm::UndefValue::get(fieldType);
    }

    llvm::Value* fieldPtr = builder_->CreateStructGEP(structType, typedPtr, static_cast<unsigned>(fieldIndex), "recfield");

    // Load field value
    const llvm::DataLayout& DL = module_->getDataLayout();
    return builder_->CreateAlignedLoad(fieldType, fieldPtr, DL.getABITypeAlign(fieldType), "recfieldval");
}

llvm::Value* IRGenerator::evaluateConstructor(ast::ConstructorExpr* expr) {
    if (!expr) {
        return nullptr;
    }

    const std::string& constructorName = expr->getConstructorName();
    const auto& arguments = expr->getArguments();

    std::vector<llvm::Value*> argValues;
    for (const auto& arg : arguments) {
        llvm::Value* argValue = evaluateExpr(arg.get());
        if (!argValue) return nullptr;
        argValues.push_back(argValue);
    }

    auto [adtAstType, tagIndex] = getConstructorIndex(constructorName);
    (void)adtAstType;

    llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
    llvm::Type* payloadPtrType = llvm::PointerType::get(context_, 0);
    const llvm::DataLayout& DL = module_->getDataLayout();
    llvm::StructType* fullType = nullptr;
    llvm::Value* rawPtr = nullptr;
    if (!argValues.empty()) {
        std::vector<llvm::Type*> fieldTypes;
        for (llvm::Value* v : argValues) fieldTypes.push_back(v->getType());
        llvm::StructType* payloadStructType = createStructTypeSafe(context_, fieldTypes);
        fullType = createStructTypeSafe(context_, {tagType, payloadStructType});
        uint64_t fullSize = DL.getTypeAllocSize(fullType);
        rawPtr = builder_->CreateCall(
            getOrCreateFirstAlloc(),
            {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), fullSize)},
            "adtheap"
        );
        llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "adtstruct");
        llvm::Value* tagGep = builder_->CreateStructGEP(fullType, structPtr, 0, "tagptr");
        builder_->CreateAlignedStore(
            llvm::ConstantInt::get(context_, llvm::APInt(64, tagIndex)),
            tagGep, llvm::Align(8));
        llvm::Value* payloadPtr = builder_->CreateStructGEP(fullType, structPtr, 1, "payloadptr");
        for (size_t i = 0; i < argValues.size(); ++i) {
            llvm::Value* toStore = argValues[i];
            llvm::Value* fieldPtr = builder_->CreateStructGEP(payloadStructType, payloadPtr, static_cast<unsigned>(i), "fieldptr");
            builder_->CreateAlignedStore(toStore, fieldPtr, llvm::Align(8));
        }
    } else {
        fullType = createStructTypeSafe(context_, std::vector<llvm::Type*>{tagType});
        uint64_t fullSize = DL.getTypeAllocSize(fullType);
        rawPtr = builder_->CreateCall(
            getOrCreateFirstAlloc(),
            {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), fullSize)},
            "adtheap"
        );
        llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "adtstruct");
        builder_->CreateAlignedStore(
            llvm::ConstantInt::get(context_, llvm::APInt(64, tagIndex)),
            builder_->CreateStructGEP(fullType, structPtr, 0, "tagptr"), llvm::Align(8));
    }
    return builder_->CreateBitCast(rawPtr, payloadPtrType, "adtptr");
}

llvm::Value* IRGenerator::evaluateMatch(ast::MatchExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    // Pattern matching IR generation:
    // 1. Evaluate the matched expression
    // 2. For each case, check if pattern matches
    // 3. If match, bind pattern variables and evaluate case body
    // 4. Use PHI nodes to merge results from all cases
    llvm::Value* matchedValue = evaluateExpr(expr->getMatchedExpr());
    if (!matchedValue) {
        return nullptr;
    }
    // Use concrete scrutinee type when in monomorphized body (e.g. Option<Int> not Option<A>)
    ast::Type* scrutineeType = expr->getScrutineeType();
    std::unique_ptr<ast::Type> scrutineeSubstituted;
    if (currentTypeSubst_ && scrutineeType) {
        scrutineeSubstituted = substituteType(scrutineeType, *currentTypeSubst_);
        if (scrutineeSubstituted) scrutineeType = scrutineeSubstituted.get();
    }
    // ADT parameters may be passed by value (struct); constructor pattern matching
    // expects a pointer (to load tag and payload). Store in an alloca if needed.
    if (!matchedValue->getType()->isPointerTy() && matchedValue->getType()->isStructTy()) {
        llvm::AllocaInst* adtAlloca = builder_->CreateAlloca(
            matchedValue->getType(), nullptr, "match_scrutinee");
        builder_->CreateAlignedStore(matchedValue, adtAlloca, llvm::Align(8));
        matchedValue = builder_->CreateBitCast(
            adtAlloca,
            llvm::PointerType::get(context_, 0),
            "match_scrutinee_ptr");
    }
    
    const auto& cases = expr->getCases();
    if (cases.empty()) {
        errorReporter_.error(
            expr->getLocation(),
            "Match expression must have at least one case"
        );
        return nullptr;
    }
    
    // Get current basic block
    llvm::BasicBlock* currentBB = builder_->GetInsertBlock();
    
    // Create basic blocks for each case and a merge block
    std::vector<llvm::BasicBlock*> caseBlocks;
    std::vector<llvm::BasicBlock*> matchBlocks; // Blocks where pattern matches
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "matchmerge", currentFunction_);
    
    // Create blocks for each case
    for (size_t i = 0; i < cases.size(); ++i) {
        caseBlocks.push_back(llvm::BasicBlock::Create(context_, "case" + std::to_string(i), currentFunction_));
        matchBlocks.push_back(llvm::BasicBlock::Create(context_, "match" + std::to_string(i), currentFunction_));
    }
    
    // Create a default block for when no pattern matches
    llvm::BasicBlock* defaultBB = llvm::BasicBlock::Create(context_, "matchdefault", currentFunction_);

    // If the match includes an explicit catch-all (wildcard/variable) case without a guard,
    // then reaching the default block should be impossible. In that scenario, we should not
    // report a compile-time error for non-exhaustiveness.
    std::function<bool(ast::Pattern*)> isCatchAll = [&](ast::Pattern* p) -> bool {
        if (!p) return false;
        if (dynamic_cast<ast::WildcardPattern*>(p) || dynamic_cast<ast::VariablePattern*>(p)) return true;
        if (auto* ap = dynamic_cast<ast::AsPattern*>(p)) return isCatchAll(ap->getPattern());
        return false;
    };
    bool hasExplicitCatchAll = false;
    for (const auto& c : cases) {
        if (!c) continue;
        if (!c->hasGuard() && isCatchAll(c->getPattern())) {
            hasExplicitCatchAll = true;
            break;
        }
    }
    // Record types: a RecordPattern with variable sub-patterns matches any record; treat as exhaustive
    if (!hasExplicitCatchAll && matchedValue->getType()->isPointerTy()) {
        for (const auto& c : cases) {
            if (c && dynamic_cast<ast::RecordPattern*>(c->getPattern())) {
                hasExplicitCatchAll = true;
                break;
            }
        }
    }
    // ADT: all cases are constructor patterns — type checker already ensured exhaustiveness
    if (!hasExplicitCatchAll) {
        bool allConstructorPatterns = true;
        for (const auto& c : cases) {
            if (!c || !dynamic_cast<ast::ConstructorPattern*>(c->getPattern())) {
                allConstructorPatterns = false;
                break;
            }
        }
        if (allConstructorPatterns && !cases.empty()) {
            hasExplicitCatchAll = true;
        }
    }
    // Bool: covering both true and false is exhaustive
    if (!hasExplicitCatchAll) {
        bool coveredTrue = false, coveredFalse = false;
        for (const auto& c : cases) {
            if (!c || c->hasGuard()) continue;
            if (auto* litPat = dynamic_cast<ast::LiteralPattern*>(c->getPattern())) {
                if (auto* litExpr = dynamic_cast<ast::LiteralExpr*>(litPat->getLiteral())) {
                    if (litExpr->getValue() == "true")  coveredTrue  = true;
                    if (litExpr->getValue() == "false") coveredFalse = true;
                }
            }
        }
        if (coveredTrue && coveredFalse) hasExplicitCatchAll = true;
    }
    // Vec patterns: Nil + Cons together are exhaustive
    if (!hasExplicitCatchAll) {
        bool hasNil = false, hasCons = false;
        for (const auto& c : cases) {
            if (!c || c->hasGuard()) continue;
            if (dynamic_cast<ast::VecNilPattern*>(c->getPattern())) hasNil = true;
            if (dynamic_cast<ast::VecConsPattern*>(c->getPattern())) hasCons = true;
        }
        if (hasNil && hasCons) hasExplicitCatchAll = true;
    }

    // Start with first case
    builder_->CreateBr(caseBlocks[0]);
    
    // Process each case
    std::vector<llvm::Value*> caseResults;
    std::vector<llvm::BasicBlock*> resultBlocks; // Blocks where case results are generated
    for (size_t i = 0; i < cases.size(); ++i) {
        builder_->SetInsertPoint(caseBlocks[i]);
        
        // Determine next block (next case or default)
        llvm::BasicBlock* nextCaseBB = (i < cases.size() - 1) ? caseBlocks[i + 1] : defaultBB;
        
        // Check if pattern matches - this will branch to matchBB or nextCaseBB
        generatePatternMatch(cases[i]->getPattern(), matchedValue, matchBlocks[i], nextCaseBB);
        
        // Pattern matched - check guard if present
        builder_->SetInsertPoint(matchBlocks[i]);
        
        // Bind pattern variables (for variable patterns, constructor patterns, etc.)
        bindPatternVariables(cases[i]->getPattern(), matchedValue, scrutineeType);
        
        // Check guard condition if present
        llvm::BasicBlock* bodyBB = matchBlocks[i];
        if (cases[i]->hasGuard()) {
            llvm::BasicBlock* guardPassBB = llvm::BasicBlock::Create(context_, "guardpass" + std::to_string(i), currentFunction_);
            llvm::BasicBlock* guardFailBB = (i < cases.size() - 1) ? caseBlocks[i + 1] : defaultBB;
            
            llvm::Value* guardValue = evaluateExpr(cases[i]->getGuard());
            if (!guardValue) {
                return nullptr;
            }
            
            // Convert guard to boolean if needed
            if (!guardValue->getType()->isIntegerTy(1)) {
                // Assume non-zero means true
                llvm::Value* zero = llvm::ConstantInt::get(guardValue->getType(), 0);
                guardValue = builder_->CreateICmpNE(guardValue, zero, "guardbool");
            }
            
            builder_->CreateCondBr(guardValue, guardPassBB, guardFailBB);
            bodyBB = guardPassBB;
            builder_->SetInsertPoint(bodyBB);
        }
        
        // Evaluate case body (guard passed or no guard)
        llvm::Value* caseResult = evaluateExpr(cases[i]->getBody());
        if (!caseResult) {
            return nullptr;
        }
        // Only branch to merge / contribute to PHI if the arm didn't already terminate
        // (e.g. via a `return` statement inside the arm body). Branching after a terminator
        // creates invalid LLVM IR ("terminator found in the middle of a basic block").
        llvm::BasicBlock* exitBB = builder_->GetInsertBlock();
        if (!bbHasTerminator(exitBB)) {
            caseResults.push_back(caseResult);
            // Use actual insert block (e.g. inner merge of ||) so PHI predecessors match
            resultBlocks.push_back(exitBB);
            builder_->CreateBr(mergeBB);
        }
    }

    // Determine result type from the arms that actually flow to the merge block.
    // If all arms terminated early (all returned), default to i64 (unit) so the
    // PHI node is still valid — the merge block is still reachable from defaultBB.
    llvm::Type* resultType = llvm::Type::getInt64Ty(context_);
    if (!caseResults.empty()) {
        if (!caseResults[0]) {
            errorReporter_.error(
                expr->getLocation(),
                "Match expression: failed to generate case results"
            );
            return nullptr;
        }
        resultType = caseResults[0]->getType();
        // If the first case is i64 but other cases produce a real (non-null) pointer,
        // prefer ptr — this handles Result<T,E> bind where Ok arm returns a closure result.
        if (resultType->isIntegerTy(64)) {
            for (llvm::Value* v : caseResults) {
                if (v && v->getType()->isPointerTy() && !llvm::isa<llvm::ConstantPointerNull>(v)) {
                    resultType = llvm::PointerType::get(context_, 0);
                    break;
                }
            }
        }
        bool hasI64 = false, hasNullPtr = false;
        for (llvm::Value* v : caseResults) {
            if (v->getType()->isIntegerTy(64)) hasI64 = true;
            if (v->getType()->isPointerTy() && llvm::isa<llvm::ConstantPointerNull>(v)) hasNullPtr = true;
        }
        if (hasI64 && hasNullPtr)
            resultType = llvm::Type::getInt64Ty(context_);
    }
    // LLVM PHI cannot have void type; use i64 0 for Unit/void match results
    if (resultType->isVoidTy())
        resultType = llvm::Type::getInt64Ty(context_);

    // Default case: no pattern matched
    builder_->SetInsertPoint(defaultBB);
    if (!hasExplicitCatchAll) {
        errorReporter_.error(
            expr->getLocation(),
            "Match expression: no pattern matched (non-exhaustive match)"
        );
    }
    llvm::Value* defaultResult = nullptr;
    if (resultType->isIntegerTy(64)) {
        defaultResult = llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
    } else if (resultType->isIntegerTy(1)) {
        defaultResult = llvm::ConstantInt::get(context_, llvm::APInt(1, 0));
    } else if (resultType->isDoubleTy()) {
        defaultResult = llvm::ConstantFP::get(context_, llvm::APFloat(0.0));
    } else if (resultType->isPointerTy()) {
        defaultResult = llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(resultType));
    } else {
        defaultResult = llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
    }
    caseResults.push_back(defaultResult);
    builder_->CreateBr(mergeBB);
    
    // Merge block: PHI node selects result
    // Normalize so all incomings match resultType: void/ptr (e.g. Unit) -> i64 0 when result is i64
    auto normalizeForPhi = [&](llvm::Value* val) -> llvm::Value* {
        if (!val) return llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
        if (val->getType()->isVoidTy()) return llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
        if (resultType->isIntegerTy(64) && val->getType()->isPointerTy())
            return llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
        if (resultType->isIntegerTy(64) && val->getType() != resultType)
            return llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true));
        // Option/ADT: different pointer types (e.g. Option<A> vs Option<B>) — bitcast to first case type
        if (resultType->isPointerTy() && val->getType()->isPointerTy() && val->getType() != resultType)
            return builder_->CreateBitCast(val, resultType, "match.option.cast");
        return val;
    };

    builder_->SetInsertPoint(mergeBB);
    llvm::PHINode* phi = builder_->CreatePHI(resultType, caseResults.size() + 1, "matchresult");

    // Add incoming values from result blocks (match blocks or guard pass blocks)
    for (size_t i = 0; i < resultBlocks.size(); ++i) {
        llvm::Value* val = caseResults[i];
        if (!val || val->getType()->isVoidTy() || (val->getType() != resultType)) val = normalizeForPhi(caseResults[i]);
        phi->addIncoming(val, resultBlocks[i]);
    }
    // Add default result
    llvm::Value* defVal = (defaultResult->getType() != resultType) ? normalizeForPhi(defaultResult) : defaultResult;
    phi->addIncoming(defVal, defaultBB);

    return phi;
}

llvm::Value* IRGenerator::evaluateBlockExpr(ast::BlockExpr* expr) {
    if (!expr || !currentFunction_) return nullptr;
    for (const auto& stmt : expr->getStatements()) {
        generateStatement(stmt.get());
    }
    if (expr->hasValueExpr()) {
        return evaluateExpr(expr->getValueExpr());
    }
    return llvm::ConstantInt::get(context_, llvm::APInt(64, 0));
}

llvm::Value* IRGenerator::evaluateIfExpr(ast::IfExpr* expr) {
    if (!expr || !currentFunction_) return nullptr;
    ast::Expr* thenBranch = expr->getThenBranch();
    ast::Expr* elseBranch = expr->getElseBranch();
    if (!thenBranch || !elseBranch) {
        errorReporter_.error(
            expr->getLocation(),
            "if expression requires both then and else branches");
        return nullptr;
    }
    llvm::Value* condValue = evaluateExpr(expr->getCondition());
    if (!condValue) return nullptr;
    llvm::Type* condType = condValue->getType();
    if (!condType->isIntegerTy(1)) {
        if (condType->isIntegerTy()) {
            condValue = builder_->CreateICmpNE(
                condValue,
                llvm::ConstantInt::get(condType, 0),
                "ifcond");
        } else if (condType->isFloatingPointTy()) {
            condValue = builder_->CreateFCmpONE(
                condValue,
                llvm::ConstantFP::get(condType, 0.0),
                "ifcond");
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "If condition must be boolean, integer, or floating-point");
            return nullptr;
        }
    }
    llvm::Function* func = currentFunction_;
    llvm::BasicBlock* thenBB = llvm::BasicBlock::Create(context_, "if.then", func);
    llvm::BasicBlock* elseBB = llvm::BasicBlock::Create(context_, "if.else", func);
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "if.cont", func);
    builder_->CreateCondBr(condValue, thenBB, elseBB);
    builder_->SetInsertPoint(thenBB);
    llvm::Value* thenVal = evaluateExpr(thenBranch);
    if (!thenVal) return nullptr;
    // then branch may contain nested control flow that changes the insert block
    llvm::BasicBlock* thenSourceBB = builder_->GetInsertBlock();
    if (!bbHasTerminator(thenSourceBB)) {
        builder_->CreateBr(mergeBB);
    }
    builder_->SetInsertPoint(elseBB);
    llvm::Value* elseVal = evaluateExpr(elseBranch);
    if (!elseVal) return nullptr;
    // When else branch is another if (else-if), the insert point is the inner merge block,
    // not elseBB. The phi must get the else value from the block that actually flows to mergeBB.
    llvm::BasicBlock* elseSourceBB = builder_->GetInsertBlock();
    if (!bbHasTerminator(elseSourceBB)) {
        builder_->CreateBr(mergeBB);
    }
    builder_->SetInsertPoint(mergeBB);
    llvm::Type* resultType = thenVal->getType();
    llvm::Type* elseType = elseVal->getType();
    // LLVM PHI cannot have void type; skip phi when both branches are void (e.g. Unit).
    if (resultType->isVoidTy()) {
        return nullptr;
    }
    // If both branches already terminated with 'ret' (not just 'br'), mergeBB has no
    // real predecessors. Don't create a PHI with zero predecessors — invalid IR.
    // Return a phantom value; the caller (ExprStmt) discards it, and the merge block
    // gets a fallback terminator from generateMonomorphizedBody / visitFunctionDecl.
    auto branchReturns = [](llvm::BasicBlock* bb) -> bool {
        if (!bb || bb->empty()) return false;
        return llvm::isa<llvm::ReturnInst>(bb->getTerminator());
    };
    if (branchReturns(thenSourceBB) && branchReturns(elseSourceBB)) {
        return llvm::ConstantInt::get(context_, llvm::APInt(64, 0));
    }
    if (resultType != elseType) {
        // Option: else is none() (null); create a proper None value with then type so match works
        if (resultType->isPointerTy() && elseType->isPointerTy() &&
            llvm::isa<llvm::ConstantPointerNull>(elseVal)) {
            elseVal = createOptionNoneAsType(resultType);
        } else if (resultType->isPointerTy() && elseType->isPointerTy()) {
            elseVal = builder_->CreateBitCast(elseVal, resultType, "if.option.cast");
        } else if (resultType->isPointerTy()) {
            // Then is Option (pointer), else is wrong type; use a None of then type so phi type is consistent
            elseVal = createOptionNoneAsType(resultType);
        } else {
            errorReporter_.error(
                expr->getLocation(),
                "if expression branches must produce the same type");
            return nullptr;
        }
    }
    llvm::PHINode* phi = builder_->CreatePHI(resultType, 2, "if.result");
    phi->addIncoming(thenVal, thenSourceBB);
    phi->addIncoming(elseVal, elseSourceBB);
    return phi;
}

llvm::Value* IRGenerator::evaluateRangeExpr(ast::RangeExpr* expr) {
    // Range as standalone expression: return nullptr (used only in for-in)
    (void)expr;
    return nullptr;
}

bool IRGenerator::generatePatternMatch(ast::Pattern* pattern, llvm::Value* value,
                                       llvm::BasicBlock* matchBB, llvm::BasicBlock* nextBB) {
    if (!pattern || !value) {
        return false;
    }
    
    // If value is a pointer (i8*), we may need to handle it differently
    // For primitive types, value should be the actual value
    // For ADTs/records/arrays, value might be a pointer
    
    // Dispatch based on pattern type
    if (auto* varPattern = dynamic_cast<ast::VariablePattern*>(pattern)) {
        // "None" and similar are parsed as VariablePattern; if the name is a known constructor, match on tag
        const std::string& name = varPattern->getName();
        auto cit = constructorIndexMap_.find(name);
        if (cit != constructorIndexMap_.end() && value->getType()->isPointerTy()) {
            auto [adtAstType, tagIndex] = cit->second;
            (void)adtAstType;
            llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
            llvm::Value* adtPtr = builder_->CreateBitCast(value, llvm::PointerType::get(context_, 0), "adtptr");
            llvm::Value* isNull = builder_->CreateICmpEQ(
                adtPtr,
                llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(adtPtr->getType())),
                "adt.isnull");
            llvm::BasicBlock* tagCheckBB = llvm::BasicBlock::Create(context_, "tagcheck", currentFunction_);
            builder_->CreateCondBr(isNull, matchBB, tagCheckBB);
            builder_->SetInsertPoint(tagCheckBB);
            std::vector<llvm::Type*> structFields = {tagType, llvm::PointerType::get(context_, 0)};
            llvm::StructType* adtType = createStructTypeSafe(context_, structFields);
            llvm::Value* tagPtr = builder_->CreateStructGEP(adtType, adtPtr, 0, "tagptr");
            llvm::Value* tag = builder_->CreateAlignedLoad(tagType, tagPtr, llvm::Align(8), "tag");
            llvm::Value* tagMatch = builder_->CreateICmpEQ(tag, llvm::ConstantInt::get(context_, llvm::APInt(64, tagIndex)), "tagcmp");
            builder_->CreateCondBr(tagMatch, matchBB, nextBB);
            return true;
        }
        // Variable pattern always matches - bind the variable
        builder_->CreateBr(matchBB);
        return true;
    }
    else if (auto* wildcardPattern = dynamic_cast<ast::WildcardPattern*>(pattern)) {
        // Wildcard pattern always matches
        builder_->CreateBr(matchBB);
        return true;
    }
    else if (auto* literalPattern = dynamic_cast<ast::LiteralPattern*>(pattern)) {
        // Literal pattern: compare value with literal
        llvm::Value* literalValue = evaluateLiteral(literalPattern->getLiteral());
        if (!literalValue) {
            return false;
        }
        
        // Ensure types are compatible for comparison
        llvm::Type* valueType = value->getType();
        llvm::Type* literalType = literalValue->getType();
        
        // Handle type promotion (int to float)
        if (valueType->isIntegerTy(64) && literalType->isDoubleTy()) {
            value = builder_->CreateSIToFP(value, literalType, "valtofloat");
            valueType = literalType;
        } else if (valueType->isDoubleTy() && literalType->isIntegerTy(64)) {
            literalValue = builder_->CreateSIToFP(literalValue, valueType, "littofloat");
            literalType = valueType;
        }
        
        // Compare values
        llvm::Value* comparison = nullptr;
        if (valueType->isIntegerTy() && literalType->isIntegerTy()) {
            comparison = builder_->CreateICmpEQ(value, literalValue, "litcmp");
        } else if (valueType->isFloatingPointTy() && literalType->isFloatingPointTy()) {
            comparison = builder_->CreateFCmpOEQ(value, literalValue, "litcmp");
        } else if (valueType->isPointerTy() && literalType->isPointerTy()) {
            // e.g. null literal vs T | null (pointer representation)
            comparison = builder_->CreateICmpEQ(value, literalValue, "litcmp");
        } else if (valueType->isIntegerTy() && literalType->isPointerTy()) {
            // T | null represented as value type (e.g. Int | null -> i64); null is 0
            llvm::Value* zero = llvm::ConstantInt::get(valueType, 0);
            comparison = builder_->CreateICmpEQ(value, zero, "nullcmp");
        } else {
            errorReporter_.error(
                pattern->getLocation(),
                "Pattern matching: cannot compare literal pattern with value type"
            );
            return false;
        }
        
        builder_->CreateCondBr(comparison, matchBB, nextBB);
        return true;
    }
    else if (auto* recordPattern = dynamic_cast<ast::RecordPattern*>(pattern)) {
        // Record pattern: extract specified fields and match subpatterns.
        // This relies on recordMetadata_ (same mechanism as field access).
        // Value may be a BitCast(alloca) when matching on a record variable, or the alloca itself.
        llvm::Value* recordKey = value;
        if (auto* cast = llvm::dyn_cast<llvm::CastInst>(value))
            recordKey = cast->getOperand(0);
        else if (auto* load = llvm::dyn_cast<llvm::LoadInst>(value))
            recordKey = load->getPointerOperand();
        auto it = recordMetadata_.find(recordKey);
        if (it == recordMetadata_.end()) {
            it = recordMetadata_.find(value);
        }
        if (it == recordMetadata_.end()) {
            for (const auto& varPair : localVars_) {
                llvm::Value* varAlloca = varPair.second;
                if (varAlloca == value || varAlloca == recordKey) {
                    auto varIt = recordMetadata_.find(varAlloca);
                    if (varIt != recordMetadata_.end()) {
                        it = varIt;
                        break;
                    }
                }
                if (recordKey != value) {
                    auto* cast = llvm::dyn_cast<llvm::CastInst>(value);
                    if (cast && cast->getOperand(0) == varAlloca) {
                        auto varIt = recordMetadata_.find(varAlloca);
                        if (varIt != recordMetadata_.end()) {
                            it = varIt;
                            break;
                        }
                    }
                }
            }
        }
        if (it == recordMetadata_.end()) {
            errorReporter_.error(pattern->getLocation(),
                                 "Pattern matching: record type information not available");
            builder_->CreateBr(nextBB);
            return false;
        }

        const RecordMetadata& meta = it->second;
        llvm::StructType* structType = meta.structType;
        if (!structType) {
            builder_->CreateBr(nextBB);
            return false;
        }

        // Use the metadata's alloca as the record pointer when available (canonical);
        // otherwise bitcast value (e.g. when value is the alloca or a cast of it).
        llvm::Value* recPtr = meta.alloca
            ? builder_->CreateBitCast(meta.alloca, llvm::PointerType::get(context_, 0), "recptr")
            : builder_->CreateBitCast(value, llvm::PointerType::get(context_, 0), "recptr");

        llvm::Function* func = currentFunction_;
        llvm::BasicBlock* curBB = builder_->GetInsertBlock();

        const auto& fields = recordPattern->getFields();
        if (fields.empty()) {
            builder_->CreateBr(matchBB);
            return true;
        }

        for (size_t i = 0; i < fields.size(); ++i) {
            const auto& fp = fields[i];
            auto nameIt = std::find(meta.fieldNames.begin(), meta.fieldNames.end(), fp.name);
            if (nameIt == meta.fieldNames.end()) {
                errorReporter_.error(pattern->getLocation(),
                                     "Pattern matching: record has no field named '" + fp.name + "'");
                builder_->CreateBr(nextBB);
                return false;
            }
            size_t fieldIndex = static_cast<size_t>(std::distance(meta.fieldNames.begin(), nameIt));
            llvm::Type* fieldTy = structType->getElementType(static_cast<unsigned>(fieldIndex));

            builder_->SetInsertPoint(curBB);
            llvm::Value* fieldPtr = builder_->CreateStructGEP(structType, recPtr, static_cast<unsigned>(fieldIndex), "recfieldptr");
            llvm::Value* fieldVal = builder_->CreateLoad(fieldTy, fieldPtr, "recfieldval");

            llvm::BasicBlock* nextFieldBB =
                (i == fields.size() - 1) ? matchBB : llvm::BasicBlock::Create(context_, "recpat_next", func);
            if (!generatePatternMatch(fp.pattern.get(), fieldVal, nextFieldBB, nextBB)) {
                return false;
            }
            curBB = nextFieldBB;
        }
        return true;
    }
    else if (auto* constructorPattern = dynamic_cast<ast::ConstructorPattern*>(pattern)) {
        // Constructor pattern: check ADT tag
        // Value should be a pointer to ADT struct {tag, payload}
        
        // Cast value to ADT struct type
        llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
        llvm::Type* payloadType = llvm::PointerType::get(context_, 0);
        std::vector<llvm::Type*> structFields = {tagType, payloadType};
        llvm::StructType* adtType = createStructTypeSafe(context_, structFields);
        
        // Cast value to a pointer (value might already be a pointer).
        // In LLVM opaque-pointer mode we avoid constructing typed pointers via getPointerTo().
        llvm::Value* adtPtr = nullptr;
        if (value->getType()->isPointerTy()) {
            adtPtr = builder_->CreateBitCast(
                value,
                llvm::PointerType::get(context_, 0),
                "adtptr"
            );
        } else {
            // Value is not a pointer - this shouldn't happen for ADTs
            errorReporter_.error(
                pattern->getLocation(),
                "Pattern matching: constructor pattern requires ADT value"
            );
            return false;
        }

        const std::string& constructorName = constructorPattern->getConstructorName();
        const auto& argPatterns = constructorPattern->getArguments();
        bool noArgConstructor = argPatterns.empty();
        auto [adtAstType, tagIndex] = getConstructorIndex(constructorName);
        llvm::Value* expectedTag = llvm::ConstantInt::get(context_, llvm::APInt(64, tagIndex));
        (void)adtAstType;

        // Never load from null: if scrutinee is null, match only no-arg constructor (e.g. Nil), else go to next case.
        llvm::Value* isNull = builder_->CreateICmpEQ(
            adtPtr,
            llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(adtPtr->getType())),
            "adt.isnull"
        );
        llvm::BasicBlock* tagCheckBB = llvm::BasicBlock::Create(context_, "tagcheck", currentFunction_);
        if (noArgConstructor) {
            builder_->CreateCondBr(isNull, matchBB, tagCheckBB);
        } else {
            builder_->CreateCondBr(isNull, nextBB, tagCheckBB);
        }
        builder_->SetInsertPoint(tagCheckBB);

        // Load tag only when value is non-null
        llvm::Value* tagPtr = builder_->CreateStructGEP(adtType, adtPtr, 0, "tagptr");
        llvm::Value* tag = builder_->CreateAlignedLoad(tagType, tagPtr, llvm::Align(8), "tag");
        llvm::Value* tagMatch = builder_->CreateICmpEQ(tag, expectedTag, "tagcmp");
        builder_->CreateCondBr(tagMatch, matchBB, nextBB);
        return true;
    }
    else if (auto* asPattern = dynamic_cast<ast::AsPattern*>(pattern)) {
        // As pattern: match inner pattern and bind to name
        // First match the inner pattern
        bool innerMatch = generatePatternMatch(asPattern->getPattern(), value, matchBB, nextBB);
        // The as-pattern name binding will be handled in bindPatternVariables
        return innerMatch;
    }
    else if (dynamic_cast<ast::VecNilPattern*>(pattern)) {
        // Match if arrayLength(value) == 0
        llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
        llvm::Function* flen = module_->getFunction("first_array_length");
        if (!flen) flen = llvm::Function::Create(
            llvm::FunctionType::get(i64, {ptrTy, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_length", module_.get());
        llvm::Value* arrPtr = builder_->CreateBitCast(value, ptrTy, "nilchkptr");
        llvm::Value* len = builder_->CreateCall(flen, {arrPtr, builder_->getInt64(0)}, "nillen");
        llvm::Value* cond = builder_->CreateICmpEQ(len, builder_->getInt64(0), "isnil");
        builder_->CreateCondBr(cond, matchBB, nextBB);
        return true;
    }
    else if (dynamic_cast<ast::VecConsPattern*>(pattern)) {
        // Match if arrayLength(value) > 0
        llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
        llvm::Function* flen = module_->getFunction("first_array_length");
        if (!flen) flen = llvm::Function::Create(
            llvm::FunctionType::get(i64, {ptrTy, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_length", module_.get());
        llvm::Value* arrPtr = builder_->CreateBitCast(value, ptrTy, "conschkptr");
        llvm::Value* len = builder_->CreateCall(flen, {arrPtr, builder_->getInt64(0)}, "conslen");
        llvm::Value* cond = builder_->CreateICmpSGT(len, builder_->getInt64(0), "iscons");
        builder_->CreateCondBr(cond, matchBB, nextBB);
        return true;
    }

    // Unknown pattern type
    errorReporter_.error(
        pattern->getLocation(),
        "Pattern matching: unsupported pattern type: " + pattern->getNodeType()
    );
    return false;
}

void IRGenerator::bindPatternVariables(ast::Pattern* pattern, llvm::Value* value, ast::Type* scrutineeType) {
    if (!pattern || !value) {
        return;
    }

    // Dispatch based on pattern type
    if (auto* varPattern = dynamic_cast<ast::VariablePattern*>(pattern)) {
        // Bind variable to value
        std::string varName = varPattern->getName();

        // If the name is a known constructor (e.g. zero-arg enum variant like North, Red),
        // it was parsed as VariablePattern but should not create a variable binding.
        if (constructorIndexMap_.count(varName)) return;

        // Allocate space for variable
        llvm::Type* varType = value->getType();
        // Skip binding void-type (Unit) variables: bind a i64 0 sentinel instead
        if (varType->isVoidTy()) {
            llvm::Value* zero = llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), 0);
            if (builder_->GetInsertBlock()) {
                llvm::AllocaInst* alloca = builder_->CreateAlloca(llvm::Type::getInt64Ty(context_), nullptr, varName);
                builder_->CreateStore(zero, alloca);
                setVariable(varName, alloca, llvm::Type::getInt64Ty(context_));
            }
            return;
        }
        // Guard: if insertion block is null, skip to avoid crash
        if (!builder_->GetInsertBlock()) return;
        llvm::AllocaInst* alloca = builder_->CreateAlloca(varType, nullptr, varName);
        builder_->CreateStore(value, alloca);
        setVariable(varName, alloca, varType);
        // If value is a record pointer (e.g. from Circle(c)), propagate metadata so c.radius works
        auto metaIt = recordMetadata_.find(value);
        if (metaIt == recordMetadata_.end() && value->getType()->isPointerTy()) {
            llvm::Value* castVal = builder_->CreateBitCast(value, llvm::PointerType::get(context_, 0), "cast");
            metaIt = recordMetadata_.find(castVal);
        }
        if (metaIt != recordMetadata_.end()) {
            recordMetadata_[alloca] = metaIt->second;
            recordMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), "allocacast")] = metaIt->second;
        }
        // If value is an array pointer, propagate array metadata so arrayLength/insertAt work.
        auto arrIt = arrayMetadata_.find(value);
        if (arrIt == arrayMetadata_.end() && value->getType()->isPointerTy()) {
            llvm::Value* castVal = builder_->CreateBitCast(value, llvm::PointerType::get(context_, 0), "castarr");
            arrIt = arrayMetadata_.find(castVal);
        }
        // If `value` is loaded from a field/slot we tracked (e.g. Option payload), look up by the load source.
        if (arrIt == arrayMetadata_.end()) {
            if (auto* load = llvm::dyn_cast<llvm::LoadInst>(value)) {
                arrIt = arrayMetadata_.find(load->getPointerOperand());
            }
        }
        if (arrIt != arrayMetadata_.end()) {
            arrayMetadata_[alloca] = arrIt->second;
            arrayMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), "allocaarrcast")] = arrIt->second;
        }
    }
    else if (auto* recordPattern = dynamic_cast<ast::RecordPattern*>(pattern)) {
        llvm::Value* recordKey = value;
        if (auto* cast = llvm::dyn_cast<llvm::CastInst>(value))
            recordKey = cast->getOperand(0);
        else if (auto* load = llvm::dyn_cast<llvm::LoadInst>(value))
            recordKey = load->getPointerOperand();
        auto it = recordMetadata_.find(recordKey);
        if (it == recordMetadata_.end())
            it = recordMetadata_.find(value);  // e.g. constructor payload passed as value
        if (it == recordMetadata_.end()) {
            for (const auto& varPair : localVars_) {
                llvm::Value* varAlloca = varPair.second;
                auto varIt = recordMetadata_.find(varAlloca);
                if (varIt != recordMetadata_.end()) {
                    it = varIt;
                    break;
                }
            }
        }
        if (it == recordMetadata_.end()) {
            errorReporter_.error(pattern->getLocation(),
                                 "Pattern matching: record type information not available for bindings");
            return;
        }
        const RecordMetadata& meta = it->second;
        llvm::StructType* structType = meta.structType;
        if (!structType) return;

        llvm::Value* recPtr = builder_->CreateBitCast(value, llvm::PointerType::get(context_, 0), "recptr");

        for (const auto& fp : recordPattern->getFields()) {
            auto nameIt = std::find(meta.fieldNames.begin(), meta.fieldNames.end(), fp.name);
            if (nameIt == meta.fieldNames.end()) continue;
            size_t fieldIndex = static_cast<size_t>(std::distance(meta.fieldNames.begin(), nameIt));
            llvm::Type* fieldTy = structType->getElementType(static_cast<unsigned>(fieldIndex));
            llvm::Value* fieldPtr = builder_->CreateStructGEP(structType, recPtr, static_cast<unsigned>(fieldIndex), "recfieldptr");
            llvm::Value* fieldVal = builder_->CreateLoad(fieldTy, fieldPtr, "recfieldval");
            bindPatternVariables(fp.pattern.get(), fieldVal);
        }
    }
    else if (auto* constructorPattern = dynamic_cast<ast::ConstructorPattern*>(pattern)) {
        const auto& argPatterns = constructorPattern->getArguments();
        // No-arg constructor (e.g. Nil): nothing to bind; value may be null so do not dereference.
        if (argPatterns.empty()) return;

        llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);

        llvm::Value* adtPtr = nullptr;
        if (value->getType()->isPointerTy()) {
            adtPtr = builder_->CreateBitCast(value, ptrTy, "adtptr");
        } else {
            errorReporter_.error(
                pattern->getLocation(),
                "Pattern matching: constructor pattern requires ADT pointer"
            );
            return;
        }

        auto [adtAstType, tagIndex] = getConstructorIndex(constructorPattern->getConstructorName());
        (void)tagIndex;
        ast::Constructor* constructor = nullptr;
        if (adtAstType && adtAstType->getConstructors().size() > 0) {
            for (const auto& c : adtAstType->getConstructors()) {
                if (!c) continue;
                if (c->getName() == constructorPattern->getConstructorName()) {
                    constructor = c.get();
                    break;
                }
            }
        }
        // Build substitution from scrutinee type (e.g. Option<Int> -> T=Int) for payload types
        std::map<std::string, ast::Type*> scrutineeSubst;
        ast::Type* effectiveScrutinee = scrutineeType;
        std::unique_ptr<ast::Type> paramScrutineeSubst;
        if (!effectiveScrutinee && currentTypeSubst_ && currentFunctionDecl_ &&
            !currentFunctionDecl_->getParameters().empty() && currentFunctionDecl_->getParameters()[0]->getType()) {
            paramScrutineeSubst = substituteType(currentFunctionDecl_->getParameters()[0]->getType(), *currentTypeSubst_);
            if (paramScrutineeSubst) effectiveScrutinee = paramScrutineeSubst.get();
        }
        if (effectiveScrutinee) {
            if (auto* param = dynamic_cast<ast::ParameterizedType*>(effectiveScrutinee)) {
                auto it = typeDeclParamsMap_.find(param->getBaseName());
                if (it != typeDeclParamsMap_.end() && it->second.size() == param->getTypeArgs().size()) {
                    for (size_t k = 0; k < it->second.size(); ++k)
                        if (param->getTypeArgs()[k])
                            scrutineeSubst[it->second[k]] = param->getTypeArgs()[k].get();
                }
            }
        }
        auto resolveArgType = [this, &scrutineeSubst](ast::Type* argType) -> ast::Type* {
            if (auto* gen = dynamic_cast<ast::GenericType*>(argType)) {
                auto it = scrutineeSubst.find(gen->getName());
                if (it != scrutineeSubst.end()) return it->second;
                auto typeIt = typeDeclsMap_.find(gen->getName());
                if (typeIt != typeDeclsMap_.end() && typeIt->second) return typeIt->second;
            }
            return argType;
        };
        // ADT layout: single block { tag, payload_struct } (inline payload)
        std::vector<llvm::Type*> fieldTypes;
        if (constructor && constructor->getArgumentTypes().size() == argPatterns.size()) {
            const auto& argTypes = constructor->getArgumentTypes();
            for (size_t j = 0; j < argPatterns.size(); ++j) {
                ast::Type* resolved = resolveArgType(argTypes[j].get());
                llvm::Type* ft = convertType(resolved);
                // When scrutineeSubst is empty (imported module, unresolved generic) but the
                // scrutinee has array metadata, the payload is a pointer type, not a scalar.
                if (ft && !ft->isPointerTy() && scrutineeSubst.empty()) {
                    auto mit = arrayMetadata_.find(value);
                    if (mit == arrayMetadata_.end()) mit = arrayMetadata_.find(adtPtr);
                    if (mit != arrayMetadata_.end()) ft = ptrTy;
                }
                fieldTypes.push_back(ft ? ft : ptrTy);
            }
        } else {
            fieldTypes.resize(argPatterns.size(), ptrTy);
        }
        llvm::StructType* payloadStructType = createStructTypeSafe(context_, fieldTypes);
        llvm::StructType* fullType = createStructTypeSafe(context_, {tagType, payloadStructType});
        llvm::Value* structPtr = builder_->CreateBitCast(adtPtr, llvm::PointerType::get(context_, 0), "adtstruct");
        llvm::Value* payloadPtr = builder_->CreateStructGEP(fullType, structPtr, 1, "payloadptr");

        if (!constructor || constructor->getArgumentTypes().size() != argPatterns.size()) {
            if (argPatterns.size() == 1) {
                // Payload is struct { single_field }; load the actual value (e.g. record pointer), don't bind payload address
                llvm::StructType* singlePayloadTy = createStructTypeSafe(context_, std::vector<llvm::Type*>{ptrTy});
                llvm::Value* payloadFieldPtr = builder_->CreateStructGEP(singlePayloadTy, payloadPtr, 0, "payloadfieldptr");
                llvm::Value* payloadVal = builder_->CreateLoad(ptrTy, payloadFieldPtr, "payloadval");
                // So match Some(b) gets array metadata: Option<Array<T>> payload -> copy from scrutinee (insertAt/deleteAt key by Option value/phi).
                auto optArrIt = arrayMetadata_.find(value);
                if (optArrIt == arrayMetadata_.end()) optArrIt = arrayMetadata_.find(adtPtr);
                if (optArrIt == arrayMetadata_.end()) optArrIt = arrayMetadata_.find(structPtr);
                if (optArrIt != arrayMetadata_.end()) {
                    arrayMetadata_[payloadVal] = optArrIt->second;
                    arrayMetadata_[builder_->CreateBitCast(payloadVal, ptrTy, "payload_arrcast")] = optArrIt->second;
                }
                // Set record metadata from scrutinee (e.g. Option<ParseResult> -> ParseResult) so rec.arr works
                if (effectiveScrutinee) {
                    ast::Type* payloadAstType = nullptr;
                    if (auto* param = dynamic_cast<ast::ParameterizedType*>(effectiveScrutinee)) {
                        if (param->getBaseName() == "Option" && param->getTypeArgs().size() == 1 && param->getTypeArgs()[0])
                            payloadAstType = param->getTypeArgs()[0].get();
                    }
                    // Sum-of-records ADT (e.g. Shape = Circle | Rectangle): get payload type from constructor's single arg
                    if (!payloadAstType && adtAstType && argPatterns.size() == 1) {
                        for (const auto& c : adtAstType->getConstructors()) {
                            if (!c || c->getName() != constructorPattern->getConstructorName()) continue;
                            const auto& ctorArgs = c->getArgumentTypes();
                            if (ctorArgs.size() == 1 && ctorArgs[0]) {
                                ast::Type* argTy = ctorArgs[0].get();
                                if (auto* gen = dynamic_cast<ast::GenericType*>(argTy)) {
                                    auto typeIt = typeDeclsMap_.find(gen->getName());
                                    if (typeIt != typeDeclsMap_.end() && typeIt->second)
                                        payloadAstType = typeIt->second;
                                } else {
                                    payloadAstType = argTy;
                                }
                                break;
                            }
                        }
                    }
                    if (payloadAstType && dynamic_cast<ast::GenericType*>(payloadAstType)) {
                        auto typeIt = typeDeclsMap_.find(static_cast<ast::GenericType*>(payloadAstType)->getName());
                        if (typeIt != typeDeclsMap_.end() && typeIt->second) payloadAstType = typeIt->second;
                    }
                    // Fallback: Option<Array<T>> but no Option-level metadata — create synthetic so Some(b) indexing works.
                    if (optArrIt == arrayMetadata_.end() && payloadAstType && payloadVal->getType()->isPointerTy()) {
                        ast::Type* elemAstType = nullptr;
                        if (auto* at = dynamic_cast<ast::ArrayType*>(payloadAstType)) elemAstType = at->getElementType();
                        else if (auto* pt = dynamic_cast<ast::ParameterizedType*>(payloadAstType))
                            if (pt->getBaseName() == "Array" && pt->getTypeArgs().size() == 1) elemAstType = pt->getTypeArgs()[0].get();
                        if (elemAstType) {
                            llvm::Type* elemLlvm = convertType(elemAstType);
                            if (elemLlvm) {
                                llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                                llvm::Function* flen = module_->getFunction("first_array_length");
                                if (!flen) flen = llvm::Function::Create(llvm::FunctionType::get(i64, {ptrTy, i64}, false), llvm::Function::ExternalLinkage, "first_array_length", module_.get());
                                llvm::AllocaInst* lenAlloca = builder_->CreateAlloca(i64, nullptr, "match_arr_len");
                                llvm::Value* lenVal = builder_->CreateCall(flen, {payloadVal, llvm::ConstantInt::get(i64, 0)}, "arrlen");
                                builder_->CreateStore(lenVal, lenAlloca);
                                ArrayMetadata synMeta;
                                synMeta.elementType = elemLlvm;
                                synMeta.size = 0;
                                synMeta.alloca = nullptr;
                                synMeta.lengthAlloca = lenAlloca;
                                arrayMetadata_[payloadVal] = synMeta;
                                arrayMetadata_[builder_->CreateBitCast(payloadVal, ptrTy, "payload_syn_cast")] = synMeta;
                            }
                        }
                    }
                    if (auto* recType = dynamic_cast<ast::RecordType*>(payloadAstType)) {
                        llvm::StructType* recStructTy = llvm::dyn_cast<llvm::StructType>(convertRecordType(recType));
                        if (recStructTy) {
                            RecordMetadata meta;
                            meta.structType = recStructTy;
                            meta.alloca = nullptr;
                            for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                            recordMetadata_[payloadVal] = meta;
                            recordMetadata_[builder_->CreateBitCast(payloadVal, ptrTy, "recptrcast")] = meta;
                        }
                    }
                }
                bindPatternVariables(argPatterns[0].get(), payloadVal);
            } else {
                std::vector<llvm::Type*> fallbackTypes(argPatterns.size(), ptrTy);
                llvm::StructType* fallbackPayloadType = createStructTypeSafe(context_, fallbackTypes);
                for (size_t j = 0; j < argPatterns.size(); ++j) {
                    llvm::Value* fieldPtr = builder_->CreateStructGEP(fallbackPayloadType, payloadPtr, static_cast<unsigned>(j), "fieldptr");
                    llvm::Value* fieldValue = builder_->CreateLoad(ptrTy, fieldPtr, "fieldval");
                    bindPatternVariables(argPatterns[j].get(), fieldValue);
                }
            }
            return;
        }

        const auto& argTypes = constructor->getArgumentTypes();
        if (argPatterns.size() > 1) {
        // Use payloadPtr (inline payload) directly; no load
        for (size_t j = 0; j < argPatterns.size(); ++j) {
            llvm::Value* fieldPtr = builder_->CreateStructGEP(payloadStructType, payloadPtr, static_cast<unsigned>(j), "fieldptr");
            llvm::Value* fieldValue = builder_->CreateAlignedLoad(fieldTypes[j], fieldPtr, llvm::Align(8), "fieldval");
            ast::Type* argType = argTypes[j].get();
            if (auto* gen = dynamic_cast<ast::GenericType*>(argType)) {
                auto typeIt = typeDeclsMap_.find(gen->getName());
                if (typeIt != typeDeclsMap_.end() && typeIt->second) {
                    argType = typeIt->second;
                }
            }
            // Single-constructor ADT with one field (e.g. Operator(op: String)): extract payload so x.op works
            // fieldValue is the full ADT pointer (tag, payload); we need the payload pointer for field access
            auto* argAdt = dynamic_cast<ast::ADTType*>(argType);
            if (argAdt && argAdt->getConstructors().size() == 1) {
                const auto& ctorArgs = argAdt->getConstructors()[0]->getArgumentTypes();
                if (ctorArgs.size() == 1) {
                    ast::Type* payloadType = ctorArgs[0].get();
                    if (auto* genPayload = dynamic_cast<ast::GenericType*>(payloadType)) {
                        auto typeIt = typeDeclsMap_.find(genPayload->getName());
                        if (typeIt != typeDeclsMap_.end() && typeIt->second) {
                            payloadType = typeIt->second;
                        }
                    }
                    llvm::Type* payloadLlvmTy = convertType(payloadType);
                    if (payloadLlvmTy) {
                        llvm::StructType* singleFieldTy = createStructTypeSafe(context_, std::vector<llvm::Type*>{payloadLlvmTy});
                        std::string fieldName = "value";  // single-constructor ADT single field
                        if (auto* varPat = dynamic_cast<ast::VariablePattern*>(argPatterns[j].get())) {
                            std::string varName = varPat->getName();
                            // Extract payload from ADT: fieldValue points to { tag, payload }; load payload
                            llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
                            std::vector<llvm::Type*> adtFields = {tagType, ptrTy};
                            llvm::StructType* adtStructTy = createStructTypeSafe(context_, adtFields);
                            llvm::Value* adtPtr = builder_->CreateBitCast(fieldValue, llvm::PointerType::get(context_, 0), "adtptr");
                            llvm::Value* payloadSlotPtr = builder_->CreateStructGEP(adtStructTy, adtPtr, 1, "payloadslot");
                            llvm::Value* payloadPtr = builder_->CreateAlignedLoad(ptrTy, payloadSlotPtr, llvm::Align(8), "payload");
                            llvm::AllocaInst* alloca = builder_->CreateAlloca(ptrTy, nullptr, varName);
                            builder_->CreateStore(payloadPtr, alloca);
                            setVariable(varName, alloca, ptrTy);
                            RecordMetadata meta;
                            meta.structType = singleFieldTy;
                            meta.fieldNames.push_back(fieldName);
                            meta.alloca = nullptr;
                            recordMetadata_[alloca] = meta;
                            recordMetadata_[builder_->CreateBitCast(alloca, ptrTy, "allocacast")] = meta;
                            continue;
                        }
                    }
                }
            }
            bindPatternVariables(argPatterns[j].get(), fieldValue);
        }
        return;
        }
        if (argPatterns.size() == 1) {
            ast::Type* argType = resolveArgType(argTypes[0].get());
            llvm::Value* valueForBinding = payloadPtr;
            if (auto* recType = dynamic_cast<ast::RecordType*>(argType)) {
                // Payload is a pointer to wrapper struct { recordPtr }; load the record pointer.
                llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
                llvm::StructType* wrapperTy = createStructTypeSafe(context_, std::vector<llvm::Type*>{ptrTy});
                llvm::Value* wrapperPtr = builder_->CreateBitCast(payloadPtr, ptrTy, "wrapperptr");
                llvm::Value* recPtrGep = builder_->CreateStructGEP(wrapperTy, wrapperPtr, 0, "recptrgep");
                valueForBinding = builder_->CreateLoad(ptrTy, recPtrGep, "recptr");
                RecordMetadata meta;
                meta.structType = llvm::dyn_cast<llvm::StructType>(convertRecordType(recType));
                meta.alloca = nullptr;
                for (const auto& f : recType->getFields()) {
                    meta.fieldNames.push_back(f->getName());
                }
                if (meta.structType) {
                    recordMetadata_[valueForBinding] = meta;
                    recordMetadata_[builder_->CreateBitCast(valueForBinding, ptrTy, "recptrcast")] = meta;
                    recordMetadata_[recPtrGep] = meta;  // RecordPattern may look up by load's pointer operand
                }
            } else {
                // Single scalar (e.g. Term(Int)): payload is pointer to struct { scalar }; load the scalar.
                llvm::Type* scalarTy = convertType(argType);
                // When scrutineeSubst is empty (imported module function not type-checked) but the
                // scrutinee has array metadata (e.g. from insertAt), the Option wraps an array
                // pointer. Override scalarTy to ptr so the load type matches what was stored,
                // preventing double-indirection in the recursive call.
                if (scalarTy && !scalarTy->isPointerTy() && scrutineeSubst.empty()) {
                    auto mit = arrayMetadata_.find(value);
                    if (mit == arrayMetadata_.end()) mit = arrayMetadata_.find(adtPtr);
                    if (mit != arrayMetadata_.end()) {
                        scalarTy = llvm::PointerType::get(context_, 0);
                    }
                }
                if (scalarTy && !scalarTy->isVoidTy()) {
                    llvm::StructType* singleFieldTy = createStructTypeSafe(context_, std::vector<llvm::Type*>{scalarTy});
                    llvm::Value* structPtr = builder_->CreateBitCast(payloadPtr, llvm::PointerType::get(context_, 0), "scalarstructptr");
                    llvm::Value* fieldPtr = builder_->CreateStructGEP(singleFieldTy, structPtr, 0, "scalarfieldptr");
                    valueForBinding = builder_->CreateAlignedLoad(scalarTy, fieldPtr, llvm::Align(8), "scalarval");
                }
            }
            // When scrutinee is Option<Array<T>> and this constructor has a single payload
            // (e.g. Some(b)), propagate or synthesize array metadata for the payload pointer
            // so arrayLength(b) and b[i] work inside the match body.
            if (effectiveScrutinee && valueForBinding->getType()->isPointerTy()) {
                auto optArrIt = arrayMetadata_.find(value);
                if (optArrIt == arrayMetadata_.end()) optArrIt = arrayMetadata_.find(adtPtr);
                if (optArrIt == arrayMetadata_.end()) optArrIt = arrayMetadata_.find(structPtr);
                ast::Type* payloadAstType = nullptr;
                if (auto* param = dynamic_cast<ast::ParameterizedType*>(effectiveScrutinee)) {
                    if (param->getBaseName() == "Option" && param->getTypeArgs().size() == 1 && param->getTypeArgs()[0]) {
                        payloadAstType = param->getTypeArgs()[0].get();
                    }
                }
                if (payloadAstType && dynamic_cast<ast::GenericType*>(payloadAstType)) {
                    auto typeIt = typeDeclsMap_.find(static_cast<ast::GenericType*>(payloadAstType)->getName());
                    if (typeIt != typeDeclsMap_.end() && typeIt->second) {
                        payloadAstType = typeIt->second;
                    }
                }
                if (optArrIt != arrayMetadata_.end()) {
                    arrayMetadata_[valueForBinding] = optArrIt->second;
                    arrayMetadata_[builder_->CreateBitCast(valueForBinding, ptrTy, "payload_arrcast_opt")] = optArrIt->second;
                } else if (payloadAstType) {
                    ast::Type* elemAstType = nullptr;
                    if (auto* at = dynamic_cast<ast::ArrayType*>(payloadAstType)) {
                        elemAstType = at->getElementType();
                    } else if (auto* pt = dynamic_cast<ast::ParameterizedType*>(payloadAstType)) {
                        if (pt->getBaseName() == "Array" && pt->getTypeArgs().size() == 1 && pt->getTypeArgs()[0]) {
                            elemAstType = pt->getTypeArgs()[0].get();
                        }
                    }
                    if (elemAstType) {
                        llvm::Type* elemLlvm = convertType(elemAstType);
                        if (elemLlvm) {
                            llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
                            llvm::Function* flen = module_->getFunction("first_array_length");
                            if (!flen) {
                                flen = llvm::Function::Create(
                                    llvm::FunctionType::get(i64, {ptrTy, i64}, false),
                                    llvm::Function::ExternalLinkage, "first_array_length", module_.get());
                            }
                            llvm::AllocaInst* lenAlloca = builder_->CreateAlloca(i64, nullptr, "match_arr_len");
                            llvm::Value* lenVal = builder_->CreateCall(
                                flen,
                                {builder_->CreateBitCast(valueForBinding, ptrTy), llvm::ConstantInt::get(i64, 0)},
                                "arrlen");
                            builder_->CreateStore(lenVal, lenAlloca);
                            ArrayMetadata synMeta;
                            synMeta.elementType = elemLlvm;
                            synMeta.size = 0;
                            synMeta.alloca = nullptr;
                            synMeta.lengthAlloca = lenAlloca;
                            arrayMetadata_[valueForBinding] = synMeta;
                            arrayMetadata_[builder_->CreateBitCast(valueForBinding, ptrTy, "payload_syn_cast_opt")] = synMeta;
                        }
                    }
                }
            }
            bindPatternVariables(argPatterns[0].get(), valueForBinding);
        } else {
            // Payload layout must match evaluateConstructor (inline payload).
            llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
            std::vector<llvm::Type*> fieldTypes;
            for (size_t j = 0; j < argPatterns.size(); ++j) {
                llvm::Type* ft = convertType(argTypes[j].get());
                fieldTypes.push_back(ft ? ft : ptrTy);
            }
            llvm::StructType* payloadStructTypeInner = createStructTypeSafe(context_, fieldTypes);
            for (size_t j = 0; j < argPatterns.size(); ++j) {
                llvm::Value* fieldPtr = builder_->CreateStructGEP(payloadStructTypeInner, payloadPtr, static_cast<unsigned>(j), "fieldptr");
                llvm::Value* fieldValue = builder_->CreateLoad(fieldTypes[j], fieldPtr, "fieldval");
                bindPatternVariables(argPatterns[j].get(), fieldValue);
            }
        }
    }
    else if (auto* asPattern = dynamic_cast<ast::AsPattern*>(pattern)) {
        // Bind the as-pattern name to the value
        std::string varName = asPattern->getName();
        llvm::Type* varType = value->getType();
        llvm::AllocaInst* alloca = builder_->CreateAlloca(varType, nullptr, varName);
        builder_->CreateStore(value, alloca);
        setVariable(varName, alloca, varType);
        
        // Also bind inner pattern variables
        bindPatternVariables(asPattern->getPattern(), value);
    }
    // VecNilPattern: no variable bindings
    else if (dynamic_cast<ast::VecNilPattern*>(pattern)) {
        return;
    }
    // VecConsPattern: bind head (element at index 0) and tail (drop 1)
    else if (auto* consPattern = dynamic_cast<ast::VecConsPattern*>(pattern)) {
        llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
        llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);

        // Determine element LLVM type from arrayMetadata_ or scrutineeType
        llvm::Type* elemTy = i64;
        auto it = arrayMetadata_.find(value);
        if (it == arrayMetadata_.end()) {
            if (auto* load = llvm::dyn_cast<llvm::LoadInst>(value))
                it = arrayMetadata_.find(load->getPointerOperand());
        }
        if (it != arrayMetadata_.end() && it->second.elementType) {
            elemTy = it->second.elementType;
        } else if (scrutineeType) {
            ast::Type* elemAstType = nullptr;
            if (auto* at = dynamic_cast<ast::ArrayType*>(scrutineeType)) {
                elemAstType = at->getElementType();
            } else if (auto* pt = dynamic_cast<ast::ParameterizedType*>(scrutineeType)) {
                if ((pt->getBaseName() == "Vec" || pt->getBaseName() == "Array")
                    && !pt->getTypeArgs().empty() && pt->getTypeArgs()[0])
                    elemAstType = pt->getTypeArgs()[0].get();
            }
            if (elemAstType) {
                llvm::Type* t = convertType(elemAstType);
                if (t) elemTy = t;
            }
        }

        // Bind head = value[0]  (value already points to first element)
        llvm::Value* arrPtr = builder_->CreateBitCast(value, ptrTy, "headarrptr");
        llvm::Value* headElemPtr = builder_->CreateGEP(elemTy, arrPtr, builder_->getInt64(0), "headptr");
        llvm::Value* headVal = builder_->CreateLoad(elemTy, headElemPtr, "headval");
        llvm::AllocaInst* headAlloca = builder_->CreateAlloca(elemTy, nullptr, consPattern->getHeadName());
        builder_->CreateStore(headVal, headAlloca);
        setVariable(consPattern->getHeadName(), headAlloca, elemTy);

        // Bind tail = first_array_drop(value, 1, elemSize)
        const llvm::DataLayout& DL = module_->getDataLayout();
        uint64_t elemSize = DL.getTypeAllocSize(elemTy);
        llvm::Function* fdrop = module_->getFunction("first_array_drop");
        if (!fdrop) fdrop = llvm::Function::Create(
            llvm::FunctionType::get(ptrTy, {ptrTy, i64, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_drop", module_.get());
        llvm::Value* tailVal = builder_->CreateCall(fdrop,
            {arrPtr, builder_->getInt64(1), builder_->getInt64(static_cast<int64_t>(elemSize))},
            "tailval");
        llvm::AllocaInst* tailAlloca = builder_->CreateAlloca(ptrTy, nullptr, consPattern->getTailName());
        builder_->CreateStore(tailVal, tailAlloca);
        setVariable(consPattern->getTailName(), tailAlloca, ptrTy);
        // Register array metadata so indexing/arrayLength work on the tail
        ArrayMetadata tailMeta;
        tailMeta.elementType = elemTy;
        tailMeta.size = 0;
        tailMeta.alloca = nullptr;
        tailMeta.lengthAlloca = nullptr;
        arrayMetadata_[tailAlloca] = tailMeta;
        arrayMetadata_[tailVal] = tailMeta;
    }
    // Wildcard and literal patterns don't bind variables
}

llvm::Value* IRGenerator::evaluateLambda(ast::LambdaExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    // Step 1: Analyze which variables need to be captured
    std::vector<std::string> captures = analyzeCaptures(expr);
    
    // Step 2: Generate closure function (with captured variables as parameters)
    llvm::Function* closureFunc = generateClosureFunction(expr, captures);
    if (!closureFunc) {
        return nullptr;
    }
    
    // Step 3: Allocate closure (function pointer + captured environment)
    llvm::Value* closure = allocateClosure(closureFunc, captures);
    
    return closure;
}

std::vector<std::string> IRGenerator::analyzeCaptures(ast::LambdaExpr* expr) {
    if (!expr) return {};

    std::set<std::string> paramNames;
    for (const auto& param : expr->getParameters())
        paramNames.insert(param->getName());

    std::set<std::string> bodyLocals;   // vars declared inside the lambda
    std::set<std::string> captureSet;
    std::vector<std::string> captures;

    std::function<void(ast::Expr*)> scanExpr;
    std::function<void(ast::Stmt*)> scanStmt;

    scanExpr = [&](ast::Expr* e) {
        if (!e) return;
        if (auto* v = dynamic_cast<ast::VariableExpr*>(e)) {
            const auto& n = v->getName();
            if (!paramNames.count(n) && !bodyLocals.count(n) && !captureSet.count(n)) {
                // It's a free variable — check if it lives in the outer scope.
                // Exclude module-level functions and ADT constructors.
                if (localVars_.count(n) && !module_->getFunction(n) &&
                    !constructorIndexMap_.count(n)) {
                    captureSet.insert(n);
                    captures.push_back(n);
                }
            }
        } else if (auto* b = dynamic_cast<ast::BinaryExpr*>(e)) {
            scanExpr(b->getLeft());
            scanExpr(b->getRight());
        } else if (auto* u = dynamic_cast<ast::UnaryExpr*>(e)) {
            scanExpr(u->getOperand());
        } else if (auto* c = dynamic_cast<ast::FunctionCallExpr*>(e)) {
            for (const auto& a : c->getArgs()) scanExpr(a.get());
        } else if (auto* i = dynamic_cast<ast::IfExpr*>(e)) {
            scanExpr(i->getCondition());
            scanExpr(i->getThenBranch());
            scanExpr(i->getElseBranch());
        } else if (auto* m = dynamic_cast<ast::MatchExpr*>(e)) {
            scanExpr(m->getMatchedExpr());
            for (const auto& mc : m->getCases()) scanExpr(mc->getBody());
        }
    };

    scanStmt = [&](ast::Stmt* s) {
        if (!s) return;
        if (auto* r = dynamic_cast<ast::ReturnStmt*>(s)) {
            scanExpr(r->getValue());
        } else if (auto* e = dynamic_cast<ast::ExprStmt*>(s)) {
            scanExpr(e->getExpr());
        } else if (auto* v = dynamic_cast<ast::VariableDecl*>(s)) {
            if (v->getInitializer()) scanExpr(v->getInitializer());
            bodyLocals.insert(v->getName());
        }
    };

    for (const auto& stmt : expr->getBody())
        scanStmt(stmt.get());

    return captures;
}

llvm::Function* IRGenerator::generateClosureFunction(ast::LambdaExpr* expr,
                                                     const std::vector<std::string>& captures) {
    if (!expr) {
        return nullptr;
    }
    
    // Generate a unique function name for this closure
    static size_t closureCounter = 0;
    std::string funcName = "closure_" + std::to_string(closureCounter++);
    
    // Build function type.
    // Capturing closures use env-ptr ABI: (ptr envptr, params...) -> ret
    // so invokeClosure can pass the env struct pointer as the first arg.
    // Non-capturing closures use: (params...) -> ret (env is null at call time).
    std::vector<llvm::Type*> paramTypes;

    // Build the env struct type while still in the outer function scope
    // (localVars_ still contains outer allocas here).
    std::vector<llvm::Type*> envFieldTypes;
    if (!captures.empty()) {
        for (const auto& captureName : captures) {
            llvm::Value* cv = getVariable(captureName);
            if (auto* a = llvm::dyn_cast<llvm::AllocaInst>(cv))
                envFieldTypes.push_back(a->getAllocatedType());
            else
                envFieldTypes.push_back(llvm::Type::getInt64Ty(context_));
        }
        paramTypes.push_back(llvm::PointerType::get(context_, 0)); // env ptr first
    }

    // Add lambda parameters (void/Unit → i8* since LLVM forbids void params)
    for (const auto& param : expr->getParameters()) {
        llvm::Type* paramType = convertType(param->getType());
        if (paramType && !paramType->isVoidTy()) {
            paramTypes.push_back(paramType);
        } else if (!paramType) {
            paramTypes.push_back(llvm::Type::getInt64Ty(context_));
        } else {
            // Unit param: use ptr (the caller passes null; we ignore it)
            paramTypes.push_back(llvm::PointerType::get(context_, 0));
        }
    }
    
    // Get return type
    llvm::Type* returnType = llvm::Type::getVoidTy(context_);
    if (expr->getReturnType()) {
        llvm::Type* rt = convertType(expr->getReturnType());
        if (rt) {
            returnType = rt;
        }
    }
    
    // Create function type
    llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);
    
    // Create function
    llvm::Function* func = llvm::Function::Create(
        funcType,
        llvm::Function::ExternalLinkage,
        funcName,
        module_.get()
    );
    
    // Save caller's insert point so we can restore after generating the closure body
    llvm::BasicBlock* savedInsertBlock = builder_->GetInsertBlock();
    
    // Set up function body
    llvm::BasicBlock* entryBB = llvm::BasicBlock::Create(context_, "entry", func);
    builder_->SetInsertPoint(entryBB);
    
    // Save current function context AND variable scope (outer vars must not bleed in)
    llvm::Function* oldFunction = currentFunction_;
    auto savedLocalVars = localVars_;
    auto savedLocalVarTypes = localVarTypes_;
    currentFunction_ = func;
    localVars_.clear();
    localVarTypes_.clear();

    // Allocate parameters on stack
    size_t paramIndex = 0;

    // Env-ptr ABI: first arg is a pointer to { capture0, capture1, ... } struct.
    // Load each capture from the env struct and register in the closure scope.
    if (!captures.empty()) {
        llvm::Argument* envArg = func->getArg(paramIndex++);
        envArg->setName("env");
        llvm::StructType* envType = nullptr;
        if (!envFieldTypes.empty())
            envType = createStructTypeSafe(context_, envFieldTypes);
        for (size_t i = 0; i < captures.size(); ++i) {
            llvm::Type* ft = envFieldTypes.empty() ? llvm::Type::getInt64Ty(context_) : envFieldTypes[i];
            llvm::Value* fieldPtr = nullptr;
            if (envType)
                fieldPtr = builder_->CreateStructGEP(envType, envArg,
                                                     static_cast<unsigned>(i),
                                                     captures[i] + "_envfield");
            else
                fieldPtr = envArg;
            llvm::Value* capturedVal = builder_->CreateLoad(ft, fieldPtr,
                                                            captures[i] + "_captval");
            llvm::AllocaInst* capAlloca = builder_->CreateAlloca(ft, nullptr, captures[i]);
            builder_->CreateStore(capturedVal, capAlloca);
            setVariable(captures[i], capAlloca, ft);
        }
    }

    // Process lambda parameters
    for (const auto& param : expr->getParameters()) {
        llvm::Argument* arg = func->getArg(paramIndex++);
        arg->setName(param->getName());

        // Allocate space for parameter (Unit → ptr since LLVM cannot alloca void)
        llvm::Type* paramType = convertType(param->getType());
        llvm::Type* allocaTy = (paramType && paramType->isVoidTy())
            ? llvm::PointerType::get(context_, 0) : paramType;
        if (allocaTy) {
            llvm::AllocaInst* alloca = builder_->CreateAlloca(allocaTy, nullptr, param->getName());
            builder_->CreateStore(arg, alloca);
            setVariable(param->getName(), alloca, paramType);
            // Register record metadata so field access works on record-type parameters
            if (param->getType()) {
                ast::RecordType* recType = nullptr;
                if (auto* rt = dynamic_cast<ast::RecordType*>(param->getType()))
                    recType = rt;
                else if (auto* gen = dynamic_cast<ast::GenericType*>(param->getType())) {
                    auto tit = typeDeclsMap_.find(gen->getName());
                    if (tit != typeDeclsMap_.end() && tit->second)
                        recType = dynamic_cast<ast::RecordType*>(tit->second);
                }
                if (recType) {
                    if (llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(convertRecordType(recType))) {
                        RecordMetadata meta;
                        meta.structType = st;
                        meta.alloca = alloca;
                        for (const auto& f : recType->getFields())
                            meta.fieldNames.push_back(f->getName());
                        recordMetadata_[alloca] = meta;
                        llvm::Value* castPtr = builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0), param->getName() + "_rptr");
                        recordMetadata_[castPtr] = meta;
                    }
                }
            }
        }
    }
    
    // Generate body
    const auto& bodyStmts = expr->getBody();
    for (size_t si = 0; si < bodyStmts.size(); ++si) {
        if (bbHasTerminator(builder_->GetInsertBlock())) break;
        ast::Stmt* stmt = bodyStmts[si].get();
        bool isLast = (si + 1 == bodyStmts.size());
        // Last ExprStmt in a non-void closure = implicit return: use the expression value.
        if (isLast && !returnType->isVoidTy()) {
            if (auto* exprStmt = dynamic_cast<ast::ExprStmt*>(stmt)) {
                llvm::Value* retVal = evaluateExpr(exprStmt->getExpr());
                if (retVal && !bbHasTerminator(builder_->GetInsertBlock()))
                    builder_->CreateRet(retVal);
                break;
            }
        }
        generateStatement(stmt);
    }

    // Add default return if no return statement yet
    {
        llvm::BasicBlock* currentBB = builder_->GetInsertBlock();
        if (currentBB && !bbHasTerminator(currentBB)) {
            if (returnType->isVoidTy()) {
                builder_->CreateRetVoid();
            } else {
                llvm::Value* defaultRet = getDefaultValue(returnType);
                builder_->CreateRet(defaultRet ? defaultRet : llvm::Constant::getNullValue(returnType));
            }
        }
    }

    // Restore function context, variable scope, and builder insert point
    currentFunction_ = oldFunction;
    localVars_ = std::move(savedLocalVars);
    localVarTypes_ = std::move(savedLocalVarTypes);
    if (savedInsertBlock)
        builder_->SetInsertPoint(savedInsertBlock);

    return func;
}

llvm::Value* IRGenerator::allocateClosure(llvm::Function* func,
                                          const std::vector<std::string>& captures) {
    if (!func) {
        return nullptr;
    }
    
    // For simplicity, we'll represent closures as a struct containing:
    // - function pointer (i8*)
    // - captured variables (as a struct)
    
    // Build captured environment struct type
    std::vector<llvm::Type*> envTypes;
    for (const auto& captureName : captures) {
        llvm::Value* capturedValue = getVariable(captureName);
        if (capturedValue) {
            if (auto* alloca = llvm::dyn_cast<llvm::AllocaInst>(capturedValue)) {
                envTypes.push_back(alloca->getAllocatedType());
            } else {
                envTypes.push_back(llvm::Type::getInt64Ty(context_));
            }
        } else {
            envTypes.push_back(llvm::Type::getInt64Ty(context_));
        }
    }
    
    // If no captures, use empty struct
    if (envTypes.empty()) {
        envTypes.push_back(llvm::Type::getInt8Ty(context_)); // Dummy field
    }
    
    llvm::StructType* envType = createStructTypeSafe(context_, envTypes);
    
    // Build closure struct: { function pointer, environment }
    std::vector<llvm::Type*> closureTypes = {
        llvm::PointerType::get(context_, 0), // Function pointer (opaque ptr)
        llvm::PointerType::get(context_, 0)  // Environment pointer (opaque ptr)
    };
    llvm::StructType* closureType = createStructTypeSafe(context_, closureTypes);

    // Heap-allocate the closure struct so it survives the creating function's stack frame.
    const llvm::DataLayout& DL = module_->getDataLayout();
    llvm::Type* i64Ty = llvm::Type::getInt64Ty(context_);
    uint64_t closureSize = DL.getTypeAllocSize(closureType);
    llvm::Value* closureRaw = builder_->CreateCall(
        getOrCreateFirstAlloc(),
        {llvm::ConstantInt::get(i64Ty, closureSize)},
        "closureheap");

    // Store function pointer
    llvm::Value* funcPtr = builder_->CreateBitCast(
        func, llvm::PointerType::get(context_, 0), "funcptr");
    llvm::Value* funcPtrPtr = builder_->CreateStructGEP(closureType, closureRaw, 0, "funcptrptr");
    builder_->CreateStore(funcPtr, funcPtrPtr);

    // Build and populate the env struct, or store null if no captures.
    if (!captures.empty()) {
        uint64_t envSize = DL.getTypeAllocSize(envType);
        llvm::Value* envRaw = builder_->CreateCall(
            getOrCreateFirstAlloc(),
            {llvm::ConstantInt::get(i64Ty, envSize)},
            "envheap");
        for (size_t i = 0; i < captures.size(); ++i) {
            llvm::Value* capturedValue = getVariable(captures[i]);
            if (capturedValue) {
                if (auto* alloca = llvm::dyn_cast<llvm::AllocaInst>(capturedValue)) {
                    llvm::Value* value = builder_->CreateLoad(alloca->getAllocatedType(), alloca,
                                                             "captval");
                    llvm::Value* fieldPtr = builder_->CreateStructGEP(envType, envRaw,
                                                                      static_cast<unsigned>(i),
                                                                      "fieldptr");
                    builder_->CreateStore(value, fieldPtr);
                }
            }
        }
        llvm::Value* envPtrPtr = builder_->CreateStructGEP(closureType, closureRaw, 1, "envptrptr");
        builder_->CreateStore(envRaw, envPtrPtr);
    } else {
        llvm::Value* envPtrPtr = builder_->CreateStructGEP(closureType, closureRaw, 1, "envptrptr");
        builder_->CreateStore(llvm::ConstantPointerNull::get(llvm::PointerType::get(context_, 0)),
                              envPtrPtr);
    }

    return closureRaw;
}

llvm::Value* IRGenerator::invokeClosure(llvm::Value* closure,
                                        const std::vector<llvm::Value*>& args,
                                        llvm::Type* returnType) {
    if (!closure) {
        return nullptr;
    }
    
    // Closure structure: { function pointer (i8*), environment pointer }
    // Reconstruct closure struct type
    llvm::Type* funcPtrType = llvm::PointerType::get(context_, 0);
    llvm::Type* envPtrType = llvm::PointerType::get(context_, 0);
    std::vector<llvm::Type*> closureStructFields = {funcPtrType, envPtrType};
    llvm::StructType* closureType = createStructTypeSafe(context_, closureStructFields);
    
    // Cast closure to a pointer for GEPs (opaque pointer mode)
    llvm::Value* closurePtr = builder_->CreateBitCast(
        closure,
        llvm::PointerType::get(context_, 0),
        "closurestructptr"
    );
    
    // Load function pointer
    llvm::Value* funcPtrPtr = builder_->CreateStructGEP(closureType, closurePtr, 0, "funcptrptr");
    llvm::Value* funcPtr = builder_->CreateLoad(funcPtrType, funcPtrPtr, "funcptr");
    
    // Load environment pointer
    llvm::Value* envPtrPtr = builder_->CreateStructGEP(closureType, closurePtr, 1, "envptrptr");
    llvm::Value* envPtr = builder_->CreateLoad(envPtrType, envPtrPtr, "envptr");
    
    // Determine function type from arguments and return type
    std::vector<llvm::Type*> paramTypes;
    
    // First parameter is environment (if not null)
    // Check if environment pointer is null
    llvm::Value* envIsNull = builder_->CreateIsNull(envPtr, "envnull");
    llvm::BasicBlock* hasEnvBB = llvm::BasicBlock::Create(context_, "hasenv", currentFunction_);
    llvm::BasicBlock* noEnvBB = llvm::BasicBlock::Create(context_, "noenv", currentFunction_);
    llvm::BasicBlock* mergeBB = llvm::BasicBlock::Create(context_, "envmerge", currentFunction_);
    
    builder_->CreateCondBr(envIsNull, noEnvBB, hasEnvBB);
    
    // Has environment: add environment type to parameters
    builder_->SetInsertPoint(hasEnvBB);
    std::vector<llvm::Type*> paramTypesWithEnv;
    paramTypesWithEnv.push_back(envPtrType); // Environment pointer
    for (llvm::Value* arg : args) {
        if (arg) {
            paramTypesWithEnv.push_back(arg->getType());
        }
    }
    
    // No environment: just argument types
    builder_->SetInsertPoint(noEnvBB);
    std::vector<llvm::Type*> paramTypesNoEnv;
    for (llvm::Value* arg : args) {
        if (arg) {
            paramTypesNoEnv.push_back(arg->getType());
        }
    }
    
    // Create function types
    if (!returnType) {
        returnType = llvm::Type::getVoidTy(context_);
    }
    llvm::FunctionType* funcTypeWithEnv = llvm::FunctionType::get(returnType, paramTypesWithEnv, false);
    llvm::FunctionType* funcTypeNoEnv = llvm::FunctionType::get(returnType, paramTypesNoEnv, false);
    
    // Cast function pointer to correct function type
    builder_->SetInsertPoint(hasEnvBB);
    llvm::Value* typedFuncPtrWithEnv = builder_->CreateBitCast(funcPtr, llvm::PointerType::get(context_, 0), "typedfuncptrenv");
    
    // Prepare call arguments: environment first, then actual arguments
    std::vector<llvm::Value*> callArgsWithEnv;
    callArgsWithEnv.push_back(envPtr);
    callArgsWithEnv.insert(callArgsWithEnv.end(), args.begin(), args.end());
    
    // Call the closure function with environment
    llvm::Value* resultWithEnv = builder_->CreateCall(funcTypeWithEnv, typedFuncPtrWithEnv, callArgsWithEnv, "closurecallenv");
    builder_->CreateBr(mergeBB);
    
    // No environment branch
    builder_->SetInsertPoint(noEnvBB);
    llvm::Value* typedFuncPtrNoEnv = builder_->CreateBitCast(funcPtr, llvm::PointerType::get(context_, 0), "typedfuncptrnoenv");
    
    // Call the closure function without environment
    llvm::Value* resultNoEnv = builder_->CreateCall(funcTypeNoEnv, typedFuncPtrNoEnv, args, "closurecallnoenv");
    builder_->CreateBr(mergeBB);
    
    // Merge results
    builder_->SetInsertPoint(mergeBB);
    if (returnType->isVoidTy()) {
        return nullptr;
    } else {
        llvm::PHINode* phi = builder_->CreatePHI(returnType, 2, "closureresult");
        phi->addIncoming(resultWithEnv, hasEnvBB);
        phi->addIncoming(resultNoEnv, noEnvBB);
        return phi;
    }
}

llvm::Value* IRGenerator::evaluateArrayLiteral(ast::ArrayLiteralExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    const auto& elements = expr->getElements();
    
    // Empty array literal [] → allocate 0-length heap array via first_array_create_empty.
    // Element type is unknown here (placeholder Array<Unit> from type checker); a default
    // alignment of 8 bytes is safe because there are no actual elements to store.
    if (elements.empty()) {
        llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
        llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
        llvm::Function* fn = module_->getFunction("first_array_create_empty");
        if (!fn) {
            fn = llvm::Function::Create(
                llvm::FunctionType::get(i8ptr, {i64}, false),
                llvm::Function::ExternalLinkage, "first_array_create_empty", module_.get());
        }
        llvm::Value* arrPtr = builder_->CreateCall(fn, {llvm::ConstantInt::get(i64, 8)}, "empty_arr");
        ArrayMetadata metadata;
        metadata.elementType = nullptr;
        metadata.size = 0;
        metadata.alloca = nullptr;
        metadata.lengthAlloca = nullptr;
        arrayMetadata_[arrPtr] = metadata;
        return arrPtr;
    }
    
    // Evaluate all element expressions
    std::vector<llvm::Value*> elementValues;
    llvm::Type* elementType = nullptr;
    
    for (const auto& element : elements) {
        llvm::Value* elemValue = evaluateExpr(element.get());
        if (!elemValue) {
            return nullptr;
        }
        
        // Determine element type from first element
        if (!elementType) {
            elementType = elemValue->getType();
        }
        
        elementValues.push_back(elemValue);
    }
    
    if (!elementType) {
        errorReporter_.error(
            expr->getLocation(),
            "Failed to determine array element type"
        );
        return nullptr;
    }
    
    // Heap-allocate the array using first_array_alloc(len, elem_size) so the
    // 16-byte header (magic + length) is in place. This ensures first_array_length()
    // works correctly when the array is passed to another function or stored in an ADT.
    size_t arraySize = elementValues.size();
    size_t elemSize = module_ ? module_->getDataLayout().getTypeStoreSize(elementType) : 8;

    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
    llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);

    llvm::Function* allocFn = module_->getFunction("first_array_alloc");
    if (!allocFn) {
        allocFn = llvm::Function::Create(
            llvm::FunctionType::get(i8ptr, {i64, i64}, false),
            llvm::Function::ExternalLinkage, "first_array_alloc", module_.get());
    }
    llvm::Value* arrPtr = builder_->CreateCall(allocFn, {
        llvm::ConstantInt::get(i64, static_cast<int64_t>(arraySize)),
        llvm::ConstantInt::get(i64, static_cast<int64_t>(elemSize))
    }, "heap_arr");

    // Store each element into the heap-allocated data region
    for (size_t i = 0; i < arraySize; ++i) {
        llvm::Value* elemPtr = builder_->CreateGEP(elementType, arrPtr,
            {builder_->getInt64(static_cast<int64_t>(i))}, "arrelem");
        builder_->CreateStore(elementValues[i], elemPtr);
    }

    // Keep metadata so reduce/filter can use the static length without reading the header
    ArrayMetadata metadata;
    metadata.elementType = elementType;
    metadata.size = static_cast<int64_t>(arraySize);
    metadata.alloca = nullptr;
    metadata.lengthAlloca = nullptr;
    arrayMetadata_[arrPtr] = metadata;

    return arrPtr;
}

llvm::Value* IRGenerator::evaluateArrayIndex(ast::ArrayIndexExpr* expr) {
    if (!expr) {
        return nullptr;
    }
    
    // Evaluate array expression
    llvm::Value* arrayValue = evaluateExpr(expr->getArray());
    if (!arrayValue) {
        return nullptr;
    }
    
    // Evaluate index expression
    llvm::Value* indexValue = evaluateExpr(expr->getIndex());
    if (!indexValue) {
        return nullptr;
    }
    
    // Ensure index is integer type
    if (!indexValue->getType()->isIntegerTy()) {
        // Convert to integer if needed
        if (indexValue->getType()->isFloatingPointTy()) {
            indexValue = builder_->CreateFPToSI(
                indexValue,
                llvm::Type::getInt64Ty(context_),
                "indextmp"
            );
        } else {
            errorReporter_.error(
                expr->getIndex()->getLocation(),
                "Array index must be an integer or floating-point number"
            );
            return nullptr;
        }
    }
    
    // Ensure index is 64-bit
    if (indexValue->getType()->getIntegerBitWidth() != 64) {
        indexValue = builder_->CreateSExt(
            indexValue,
            llvm::Type::getInt64Ty(context_),
            "indexext"
        );
    }
    
    // Look up array metadata
    // arrayValue might be a direct array pointer (i8*) or the result of loading from a variable
    auto it = arrayMetadata_.find(arrayValue);
    
    if (it == arrayMetadata_.end()) {
        // arrayValue may be a load from a variable (LoadInst); find the alloca we loaded from
        if (llvm::LoadInst* loadInst = llvm::dyn_cast<llvm::LoadInst>(arrayValue)) {
            llvm::Value* loadedFrom = loadInst->getPointerOperand();
            it = arrayMetadata_.find(loadedFrom);
        }
    }
    if (it == arrayMetadata_.end()) {
        // Array not found in metadata
        errorReporter_.error(
            expr->getLocation(),
            "Array indexing: array type information not available"
        );
        return nullptr;
    }
    
    ArrayMetadata& metadata = it->second;
    llvm::Type* elementType = metadata.elementType;
    // Guard: null, void, function, or label type cannot be loaded → fall back to i64.
    if (!elementType || elementType->isVoidTy() || elementType->isFunctionTy() ||
        elementType->isLabelTy() || elementType->isMetadataTy()) {
        elementType = llvm::Type::getInt64Ty(context_);
    }
    size_t arraySize = metadata.size;
    llvm::Value* arrayBase = metadata.alloca
        ? llvm::cast<llvm::Value>(metadata.alloca)
        : arrayValue;  // heap-backed: array value is the element pointer
    
    // Get current basic block
    llvm::BasicBlock* currentBB = builder_->GetInsertBlock();
    
    // Bounds checking: use constant size or load from lengthAlloca for heap arrays
    llvm::Value* sizeVal = nullptr;
    if (metadata.lengthAlloca) {
        sizeVal = builder_->CreateLoad(llvm::Type::getInt64Ty(context_), metadata.lengthAlloca, "arrlen");
    } else if (arraySize > 0 || metadata.alloca) {
        // Known static size (literal array or stack-backed array).
        sizeVal = llvm::ConstantInt::get(context_, llvm::APInt(64, arraySize));
    } else {
        // Unknown size (e.g. Array/Vec function parameter): query at runtime.
        llvm::Function* flen = module_->getFunction("first_array_length");
        if (!flen) {
            flen = llvm::Function::Create(
                llvm::FunctionType::get(llvm::Type::getInt64Ty(context_),
                    {llvm::PointerType::get(context_, 0), llvm::Type::getInt64Ty(context_)}, false),
                llvm::Function::ExternalLinkage, "first_array_length", module_.get());
        }
        sizeVal = builder_->CreateCall(flen, {arrayValue, builder_->getInt64(0)}, "arrlen");
    }

    llvm::BasicBlock* inBoundsBB = llvm::BasicBlock::Create(context_, "inbounds", currentFunction_);
    llvm::BasicBlock* outOfBoundsBB = llvm::BasicBlock::Create(context_, "outofbounds", currentFunction_);
    llvm::BasicBlock* continueBB = llvm::BasicBlock::Create(context_, "boundscont", currentFunction_);
    
    llvm::Value* zero = llvm::ConstantInt::get(context_, llvm::APInt(64, 0));
    llvm::Value* geZero = builder_->CreateICmpSGE(indexValue, zero, "gezero");
    llvm::Value* ltSize = builder_->CreateICmpSLT(indexValue, sizeVal, "ltsize");
    llvm::Value* inBounds = builder_->CreateAnd(geZero, ltSize, "inbounds");
    
    builder_->CreateCondBr(inBounds, inBoundsBB, outOfBoundsBB);
    
    // In bounds: load element
    builder_->SetInsertPoint(inBoundsBB);
    
    llvm::Value* elemPtr = nullptr;
    if (metadata.alloca) {
        llvm::ArrayType* arrayType = llvm::ArrayType::get(elementType, arraySize);
        elemPtr = builder_->CreateGEP(arrayType, arrayBase,
            {builder_->getInt64(0), indexValue}, "arrelem");
    } else {
        // heap-backed: base is pointer to first element; GEP(elementType, base, index)
        elemPtr = builder_->CreateGEP(elementType, arrayBase, indexValue, "arrelem");
    }
    
    llvm::Value* elemValue = builder_->CreateLoad(elementType, elemPtr, "arrelemval");
    builder_->CreateBr(continueBB);
    
    // Out of bounds: use default value (null/zero for the element type)
    builder_->SetInsertPoint(outOfBoundsBB);
    llvm::Value* defaultValue = nullptr;
    if (elementType->isIntegerTy(64)) {
        defaultValue = llvm::ConstantInt::get(context_, llvm::APInt(64, 0));
    } else if (elementType->isDoubleTy()) {
        defaultValue = llvm::ConstantFP::get(context_, llvm::APFloat(0.0));
    } else if (elementType->isIntegerTy(1)) {
        defaultValue = llvm::ConstantInt::get(context_, llvm::APInt(1, 0));
    } else if (elementType->isPointerTy()) {
        defaultValue = llvm::ConstantPointerNull::get(llvm::cast<llvm::PointerType>(elementType));
    } else {
        errorReporter_.error(
            expr->getLocation(),
            "Array index out of bounds"
        );
        return nullptr;
    }
    builder_->CreateBr(continueBB);
    
    // Continue: phi node to merge results
    builder_->SetInsertPoint(continueBB);
    llvm::PHINode* phi = builder_->CreatePHI(elementType, 2, "arrindex");
    phi->addIncoming(elemValue, inBoundsBB);
    phi->addIncoming(defaultValue, outOfBoundsBB);
    
    return phi;
}

void IRGenerator::generateAssignmentStmt(ast::AssignmentStmt* stmt) {
    if (!stmt) {
        return;
    }
    
    // Evaluate the value expression
    llvm::Value* value = evaluateExpr(stmt->getValue());
    if (!value) {
        errorReporter_.error(
            stmt->getLocation(),
            "Failed to evaluate assignment value"
        );
        return;
    }
    
    // Get the target (must be a variable expression)
    ast::Expr* targetExpr = stmt->getTarget();
    if (auto* varExpr = dynamic_cast<ast::VariableExpr*>(targetExpr)) {
        std::string varName = varExpr->getName();
        llvm::Value* alloca = getVariable(varName);
        
        if (!alloca) {
            errorReporter_.error(
                stmt->getLocation(),
                "Undefined variable: " + varName
            );
            return;
        }
        
        // Store the value to the variable's alloca
        builder_->CreateStore(value, alloca);
    } else {
        errorReporter_.error(
            stmt->getLocation(),
            "Assignment target must be a variable"
        );
    }
}

void IRGenerator::generateForInStmt(ast::ForInStmt* stmt) {
    if (!stmt || !currentFunction_) return;

    llvm::Type* i64 = llvm::Type::getInt64Ty(context_);
    llvm::Type* i8ptr = llvm::PointerType::get(context_, 0);
    const std::string& varName = stmt->getVariableName();
    ast::Expr* iterable = stmt->getIterable();

    // Case 1: Range expression (Haskell-style: 1..5 step 1, or 1,3..9 step 2, or 10,8..2 step -2)
    if (auto* rangeExpr = dynamic_cast<ast::RangeExpr*>(iterable)) {
        llvm::Value* startVal = evaluateExpr(rangeExpr->getStart());
        llvm::Value* endVal = evaluateExpr(rangeExpr->getEnd());
        if (!startVal || !endVal) {
            errorReporter_.error(stmt->getLocation(), "Failed to evaluate range bounds");
            return;
        }
        if (startVal->getType() != i64)
            startVal = builder_->CreateSExtOrTrunc(startVal, i64, "start.i64");
        if (endVal->getType() != i64)
            endVal = builder_->CreateSExtOrTrunc(endVal, i64, "end.i64");

        llvm::Value* stepVal;
        if (rangeExpr->hasStepHint()) {
            llvm::Value* secondVal = evaluateExpr(rangeExpr->getStepHint());
            if (!secondVal) {
                errorReporter_.error(stmt->getLocation(), "Failed to evaluate range step hint");
                return;
            }
            if (secondVal->getType() != i64)
                secondVal = builder_->CreateSExtOrTrunc(secondVal, i64, "second.i64");
            stepVal = builder_->CreateSub(secondVal, startVal, "range.step");
        } else {
            stepVal = builder_->getInt64(1);
        }

        llvm::BasicBlock* condBB = llvm::BasicBlock::Create(context_, "for.cond", currentFunction_);
        llvm::BasicBlock* bodyBB = llvm::BasicBlock::Create(context_, "for.body", currentFunction_);
        llvm::BasicBlock* exitBB = llvm::BasicBlock::Create(context_, "for.exit", currentFunction_);

        llvm::AllocaInst* iAlloca = builder_->CreateAlloca(i64, nullptr, "for.i");
        llvm::AllocaInst* stepAlloca = builder_->CreateAlloca(i64, nullptr, "for.step");
        builder_->CreateStore(startVal, iAlloca);
        builder_->CreateStore(stepVal, stepAlloca);
        builder_->CreateBr(condBB);

        builder_->SetInsertPoint(condBB);
        llvm::Value* i = builder_->CreateLoad(i64, iAlloca, "i");
        llvm::Value* step = builder_->CreateLoad(i64, stepAlloca, "step");
        llvm::Value* stepPos = builder_->CreateICmpSGT(step, builder_->getInt64(0), "step.pos");
        llvm::Value* le = builder_->CreateICmpSLE(i, endVal, "i.le.end");
        llvm::Value* ge = builder_->CreateICmpSGE(i, endVal, "i.ge.end");
        llvm::Value* lt = builder_->CreateICmpSLT(i, endVal, "i.lt.end");
        llvm::Value* gt = builder_->CreateICmpSGT(i, endVal, "i.gt.end");
        llvm::Value* cmp;
        if (rangeExpr->isInclusive()) {
            llvm::Value* posOk = builder_->CreateAnd(stepPos, le, "pos.incl");
            llvm::Value* negOk = builder_->CreateAnd(builder_->CreateNot(stepPos), ge, "neg.incl");
            cmp = builder_->CreateOr(posOk, negOk, "for.cmp");
        } else {
            llvm::Value* posOk = builder_->CreateAnd(stepPos, lt, "pos.excl");
            llvm::Value* negOk = builder_->CreateAnd(builder_->CreateNot(stepPos), gt, "neg.excl");
            cmp = builder_->CreateOr(posOk, negOk, "for.cmp");
        }
        builder_->CreateCondBr(cmp, bodyBB, exitBB);

        builder_->SetInsertPoint(bodyBB);
        setVariable(varName, iAlloca, i64);
        for (const auto& s : stmt->getBody()) {
            generateStatement(s.get());
        }
        llvm::Value* iCur = builder_->CreateLoad(i64, iAlloca, "i");
        llvm::Value* stepCur = builder_->CreateLoad(i64, stepAlloca, "step");
        llvm::Value* iNext = builder_->CreateAdd(iCur, stepCur, "i.next");
        builder_->CreateStore(iNext, iAlloca);
        builder_->CreateBr(condBB);

        builder_->SetInsertPoint(exitBB);
        return;
    }

    // Case 1b: ArrayBuf - iterate over bytes (0..length-1), element type Int
    if (stmt->getIterableKind() == ast::IterableKind::ArrayBuf) {
        llvm::Value* bufVal = evaluateExpr(iterable);
        if (!bufVal) {
            errorReporter_.error(stmt->getLocation(), "Failed to evaluate ArrayBuf iterable");
            return;
        }
        if (bufVal->getType() != i8ptr)
            bufVal = builder_->CreatePointerCast(bufVal, i8ptr, "buf.ptr");
        llvm::Function* lenFn = module_->getFunction("first_arraybuf_length");
        if (!lenFn)
            lenFn = llvm::Function::Create(
                llvm::FunctionType::get(i64, {i8ptr}, false),
                llvm::Function::ExternalLinkage, "first_arraybuf_length", module_.get());
        llvm::Function* getFn = module_->getFunction("first_arraybuf_get");
        if (!getFn)
            getFn = llvm::Function::Create(
                llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                llvm::Function::ExternalLinkage, "first_arraybuf_get", module_.get());
        llvm::Value* len = builder_->CreateCall(lenFn, {bufVal}, "buf.len");
        llvm::AllocaInst* idxAlloca = builder_->CreateAlloca(i64, nullptr, "for.idx");
        builder_->CreateStore(builder_->getInt64(0), idxAlloca);
        llvm::BasicBlock* condBB = llvm::BasicBlock::Create(context_, "for.cond", currentFunction_);
        llvm::BasicBlock* bodyBB = llvm::BasicBlock::Create(context_, "for.body", currentFunction_);
        llvm::BasicBlock* exitBB = llvm::BasicBlock::Create(context_, "for.exit", currentFunction_);
        builder_->CreateBr(condBB);
        builder_->SetInsertPoint(condBB);
        llvm::Value* idx = builder_->CreateLoad(i64, idxAlloca, "idx");
        llvm::Value* cmp = builder_->CreateICmpSLT(idx, len, "for.cmp");
        builder_->CreateCondBr(cmp, bodyBB, exitBB);
        builder_->SetInsertPoint(bodyBB);
        llvm::Value* byteVal = builder_->CreateCall(getFn, {bufVal, idx}, "byte");
        llvm::AllocaInst* elemAlloca = builder_->CreateAlloca(i64, nullptr, varName);
        builder_->CreateStore(byteVal, elemAlloca);
        setVariable(varName, elemAlloca, i64);
        for (const auto& s : stmt->getBody()) {
            generateStatement(s.get());
        }
        llvm::Value* idxNext = builder_->CreateAdd(idx, builder_->getInt64(1), "idx.next");
        builder_->CreateStore(idxNext, idxAlloca);
        builder_->CreateBr(condBB);
        builder_->SetInsertPoint(exitBB);
        return;
    }

    // Case 2: Array - iterate using array metadata (heap-backed or stack-backed)
    llvm::Value* arrayVal = evaluateExpr(iterable);
    if (!arrayVal) {
        errorReporter_.error(stmt->getLocation(), "Failed to evaluate iterable");
        return;
    }

    // Resolve array metadata (direct or through a load)
    ArrayMetadata* meta = nullptr;
    {
        auto it = arrayMetadata_.find(arrayVal);
        if (it != arrayMetadata_.end()) {
            meta = &it->second;
        } else if (auto* load = llvm::dyn_cast<llvm::LoadInst>(arrayVal)) {
            it = arrayMetadata_.find(load->getPointerOperand());
            if (it != arrayMetadata_.end()) meta = &it->second;
        }
    }
    if (!meta || !meta->elementType) {
        errorReporter_.error(stmt->getLocation(), "for-in over non-array or array without metadata");
        return;
    }

    llvm::Type* elemTy = meta->elementType;

    // Determine array length (compile-time or runtime)
    llvm::Value* lenVal = nullptr;
    if (meta->lengthAlloca) {
        lenVal = builder_->CreateLoad(i64, meta->lengthAlloca, "for.len");
    } else if (meta->size > 0) {
        lenVal = builder_->getInt64(static_cast<int64_t>(meta->size));
    } else {
        llvm::Function* flen = module_->getFunction("first_array_length");
        if (!flen)
            flen = llvm::Function::Create(
                llvm::FunctionType::get(i64, {i8ptr, i64}, false),
                llvm::Function::ExternalLinkage, "first_array_length", module_.get());
        lenVal = builder_->CreateCall(flen, {arrayVal, builder_->getInt64(0)}, "for.len");
    }

    llvm::AllocaInst* idxAlloca = builder_->CreateAlloca(i64, nullptr, "for.idx");
    builder_->CreateStore(builder_->getInt64(0), idxAlloca);

    llvm::BasicBlock* condBB = llvm::BasicBlock::Create(context_, "for.cond", currentFunction_);
    llvm::BasicBlock* bodyBB = llvm::BasicBlock::Create(context_, "for.body", currentFunction_);
    llvm::BasicBlock* exitBB = llvm::BasicBlock::Create(context_, "for.exit", currentFunction_);

    builder_->CreateBr(condBB);
    builder_->SetInsertPoint(condBB);
    llvm::Value* idx = builder_->CreateLoad(i64, idxAlloca, "idx");
    llvm::Value* cmp = builder_->CreateICmpSLT(idx, lenVal, "for.cmp");
    builder_->CreateCondBr(cmp, bodyBB, exitBB);

    builder_->SetInsertPoint(bodyBB);
    llvm::Value* elemPtr;
    if (meta->alloca) {
        // Stack-backed array: GEP into the array struct
        llvm::ArrayType* arrType = llvm::ArrayType::get(elemTy, static_cast<uint64_t>(meta->size));
        elemPtr = builder_->CreateGEP(arrType, meta->alloca, {builder_->getInt64(0), idx}, "elem.ptr");
    } else {
        // Heap-backed array: arrayVal points directly to element data
        elemPtr = builder_->CreateGEP(elemTy, arrayVal, idx, "elem.ptr");
    }
    llvm::Value* elemVal = builder_->CreateLoad(elemTy, elemPtr, "elem");
    llvm::AllocaInst* elemAlloca = builder_->CreateAlloca(elemTy, nullptr, varName);
    builder_->CreateStore(elemVal, elemAlloca);
    setVariable(varName, elemAlloca, elemTy);

    for (const auto& s : stmt->getBody()) {
        generateStatement(s.get());
    }
    llvm::Value* idxNext = builder_->CreateAdd(idx, builder_->getInt64(1), "idx.next");
    builder_->CreateStore(idxNext, idxAlloca);
    builder_->CreateBr(condBB);

    builder_->SetInsertPoint(exitBB);
}

void IRGenerator::generateSelectStmt(ast::SelectStmt* stmt) {
    if (!stmt || !currentFunction_) return;
    const auto& branches = stmt->getBranches();
    if (branches.empty()) return;

    llvm::Type* ptrTy = llvm::PointerType::get(context_, 0);
    llvm::Type* i32Ty = llvm::Type::getInt32Ty(context_);
    llvm::Type* i64Ty = llvm::Type::getInt64Ty(context_);

    ast::SelectBranch* elseBranch = nullptr;
    for (const auto& b : branches)
        if (b->getKind() == ast::SelectBranch::Kind::Else) { elseBranch = b.get(); break; }

    // Collect receive branches
    std::vector<ast::SelectBranch*> recvBranches;
    for (const auto& b : branches)
        if (b->getKind() == ast::SelectBranch::Kind::Receive && b->getChannelExpr())
            recvBranches.push_back(b.get());

    int n = static_cast<int>(recvBranches.size());

    llvm::BasicBlock* doneBB = llvm::BasicBlock::Create(context_, "select.done", currentFunction_);

    // Hoist allocas for channel array and output slot into the entry block
    llvm::BasicBlock& entryBlock = currentFunction_->getEntryBlock();
    llvm::ArrayType* arrTy = llvm::ArrayType::get(ptrTy, n > 0 ? n : 1);
    llvm::AllocaInst* chArr = new llvm::AllocaInst(arrTy, 0, nullptr, llvm::Align(8),
                                                    "sel.chans", &*entryBlock.getFirstInsertionPt());
    llvm::AllocaInst* outSlot = new llvm::AllocaInst(ptrTy, 0, nullptr, llvm::Align(8),
                                                      "sel.out", &*entryBlock.getFirstInsertionPt());

    llvm::PointerType* ptrTyCast = llvm::cast<llvm::PointerType>(ptrTy);
    // Store null into output slot and fill channel array
    builder_->CreateStore(llvm::ConstantPointerNull::get(ptrTyCast), outSlot);
    for (int i = 0; i < n; i++) {
        llvm::Value* ch = evaluateExpr(recvBranches[i]->getChannelExpr());
        if (!ch) ch = llvm::ConstantPointerNull::get(ptrTyCast);
        llvm::Value* slot = builder_->CreateConstGEP2_32(arrTy, chArr, 0, i, "sel.ch.slot");
        builder_->CreateStore(ch, slot);
    }

    // Cast chArr to ptr for the runtime call
    llvm::Value* chArrPtr = builder_->CreateBitCast(chArr, ptrTy, "sel.chans.ptr");

    int nonblocking = (elseBranch != nullptr) ? 1 : 0;
    llvm::Function* selectFn = getOrCreateChannelSelect(module_.get(), context_);
    llvm::Value* idx = builder_->CreateCall(
        selectFn,
        {chArrPtr, llvm::ConstantInt::get(i32Ty, n), outSlot, llvm::ConstantInt::get(i32Ty, nonblocking)},
        "sel.idx");

    // If nonblocking and idx == -1 → else branch
    llvm::BasicBlock* dispatchBB = llvm::BasicBlock::Create(context_, "select.dispatch", currentFunction_);
    if (elseBranch) {
        llvm::BasicBlock* elseBB = llvm::BasicBlock::Create(context_, "select.else", currentFunction_);
        llvm::Value* isNeg = builder_->CreateICmpEQ(idx, llvm::ConstantInt::get(i32Ty, -1), "sel.none");
        builder_->CreateCondBr(isNeg, elseBB, dispatchBB);
        builder_->SetInsertPoint(elseBB);
        if (elseBranch->getStatement()) generateStatement(elseBranch->getStatement());
        if (!bbHasTerminator(builder_->GetInsertBlock())) builder_->CreateBr(doneBB);
    } else {
        builder_->CreateBr(dispatchBB);
    }

    // Switch dispatch: idx → per-branch hit block
    builder_->SetInsertPoint(dispatchBB);
    llvm::BasicBlock* defaultBB = llvm::BasicBlock::Create(context_, "select.default", currentFunction_);
    llvm::SwitchInst* sw = builder_->CreateSwitch(idx, defaultBB, n);

    // defaultBB: unreachable (select blocked until a channel was ready)
    builder_->SetInsertPoint(defaultBB);
    builder_->CreateUnreachable();

    for (int i = 0; i < n; i++) {
        llvm::BasicBlock* hitBB = llvm::BasicBlock::Create(context_, "select.hit." + std::to_string(i), currentFunction_);
        sw->addCase(llvm::cast<llvm::ConstantInt>(llvm::ConstantInt::get(i32Ty, i)), hitBB);

        builder_->SetInsertPoint(hitBB);
        llvm::Value* rawVal = builder_->CreateAlignedLoad(ptrTy, outSlot, llvm::Align(8), "sel.raw");

        ast::SelectBranch* branch = recvBranches[i];
        if (!branch->getVarName().empty()) {
            llvm::AllocaInst* existing = getVariable(branch->getVarName());
            if (!existing) {
                existing = new llvm::AllocaInst(i64Ty, 0, nullptr, llvm::Align(8),
                                                branch->getVarName(), &*entryBlock.getFirstInsertionPt());
                setVariable(branch->getVarName(), existing, i64Ty);
            }
            llvm::Type* varTy = existing->getAllocatedType();
            llvm::Value* val = varTy->isPointerTy()
                ? rawVal
                : builder_->CreateAlignedLoad(varTy, rawVal, llvm::Align(8), "sel.unbox");
            builder_->CreateAlignedStore(val, existing, llvm::Align(8));
        }
        if (branch->getStatement()) generateStatement(branch->getStatement());
        if (!bbHasTerminator(builder_->GetInsertBlock())) builder_->CreateBr(doneBB);
    }

    builder_->SetInsertPoint(doneBB);
}

void IRGenerator::generateLoopStmt(ast::LoopStmt* stmt) {
    if (!stmt || !currentFunction_) return;

    llvm::BasicBlock* headerBB = llvm::BasicBlock::Create(context_, "loop.header", currentFunction_);
    llvm::BasicBlock* exitBB   = llvm::BasicBlock::Create(context_, "loop.exit",   currentFunction_);

    builder_->CreateBr(headerBB);
    builder_->SetInsertPoint(headerBB);

    loopExitBlocks_.push_back(exitBB);
    for (const auto& s : stmt->getBody()) {
        generateStatement(s.get());
        // If the last statement terminated the block (e.g. break), stop.
        if (bbHasTerminator(builder_->GetInsertBlock())) break;
    }
    loopExitBlocks_.pop_back();

    // If the body didn't terminate (no break), branch back to header.
    if (!bbHasTerminator(builder_->GetInsertBlock())) {
        builder_->CreateBr(headerBB);
    }

    builder_->SetInsertPoint(exitBB);
}

void IRGenerator::generateBreakStmt(ast::BreakStmt* stmt) {
    if (loopExitBlocks_.empty()) return;
    builder_->CreateBr(loopExitBlocks_.back());
    // Insert a dead block so subsequent code has somewhere to emit
    llvm::BasicBlock* deadBB = llvm::BasicBlock::Create(context_, "break.dead", currentFunction_);
    builder_->SetInsertPoint(deadBB);
}

std::unique_ptr<ast::Type> IRGenerator::substituteType(ast::Type* type,
                                                       const std::map<std::string, ast::Type*>& substitutions) {
    if (!type) {
        return nullptr;
    }
    
    SourceLocation loc = type->getLocation();
    
    // If it's a generic type parameter, substitute it
    if (auto* genType = dynamic_cast<ast::GenericType*>(type)) {
        std::string paramName = genType->getName();
        auto it = substitutions.find(paramName);
        if (it != substitutions.end()) {
            // Return a copy of the substituted type
            return copyType(it->second);
        } else {
            // Type parameter not found in substitutions - return as-is
            // This might be an error, but we'll let the caller handle it
            return std::make_unique<ast::GenericType>(loc, paramName);
        }
    }
    
    // If it's a parameterized type, substitute type arguments
    if (auto* paramType = dynamic_cast<ast::ParameterizedType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> substitutedArgs;
        for (const auto& arg : paramType->getTypeArgs()) {
            auto subArg = substituteType(arg.get(), substitutions);
            if (subArg) {
                substitutedArgs.push_back(std::move(subArg));
            } else {
                return nullptr;
            }
        }
        return std::make_unique<ast::ParameterizedType>(
            loc, paramType->getBaseName(), std::move(substitutedArgs)
        );
    }
    
    // If it's an array type, substitute element type
    if (auto* arrType = dynamic_cast<ast::ArrayType*>(type)) {
        auto subElement = substituteType(arrType->getElementType(), substitutions);
        if (subElement) {
            return std::make_unique<ast::ArrayType>(loc, std::move(subElement));
        }
        return nullptr;
    }
    
    // If it's a record type, substitute field types
    if (auto* recType = dynamic_cast<ast::RecordType*>(type)) {
        std::vector<std::unique_ptr<ast::RecordField>> substitutedFields;
        for (const auto& field : recType->getFields()) {
            auto subFieldType = substituteType(field->getType(), substitutions);
            if (subFieldType) {
                substitutedFields.push_back(std::make_unique<ast::RecordField>(
                    field->getLocation(), field->getName(), std::move(subFieldType)
                ));
            } else {
                return nullptr;
            }
        }
        return std::make_unique<ast::RecordType>(loc, std::move(substitutedFields));
    }
    
    // If it's a function type, substitute parameter and return types
    if (auto* funcType = dynamic_cast<ast::FunctionType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> substitutedParams;
        for (const auto& paramType : funcType->getParamTypes()) {
            auto subParam = substituteType(paramType.get(), substitutions);
            if (subParam) {
                substitutedParams.push_back(std::move(subParam));
            } else {
                return nullptr;
            }
        }
        auto subReturn = substituteType(funcType->getReturnType(), substitutions);
        if (subReturn) {
            return std::make_unique<ast::FunctionType>(
                loc, std::move(substitutedParams), std::move(subReturn), funcType->isInteraction()
            );
        }
        return nullptr;
    }
    
    // If it's an ADT type, substitute in constructor argument types
    if (auto* adtType = dynamic_cast<ast::ADTType*>(type)) {
        std::vector<std::unique_ptr<ast::Constructor>> constructors;
        for (const auto& c : adtType->getConstructors()) {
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
        return std::make_unique<ast::ADTType>(loc, adtType->getName(), std::move(constructors));
    }

    // For primitive types and other types, return a copy
    return copyType(type);
}

std::unique_ptr<ast::Type> IRGenerator::copyType(ast::Type* type) {
    if (!type) {
        return nullptr;
    }
    
    SourceLocation loc = type->getLocation();
    
    if (auto* prim = dynamic_cast<ast::PrimitiveType*>(type)) {
        return std::make_unique<ast::PrimitiveType>(loc, prim->getKind());
    }
    
    if (auto* gen = dynamic_cast<ast::GenericType*>(type)) {
        return std::make_unique<ast::GenericType>(loc, gen->getName());
    }
    
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
        auto elementCopy = copyType(arr->getElementType());
        if (!elementCopy) return nullptr;
        return std::make_unique<ast::ArrayType>(loc, std::move(elementCopy));
    }
    
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        std::vector<std::unique_ptr<ast::RecordField>> fieldsCopy;
        for (const auto& field : rec->getFields()) {
            auto fieldTypeCopy = copyType(field->getType());
            if (!fieldTypeCopy) return nullptr;
            fieldsCopy.push_back(std::make_unique<ast::RecordField>(
                field->getLocation(), field->getName(), std::move(fieldTypeCopy)
            ));
        }
        return std::make_unique<ast::RecordType>(loc, std::move(fieldsCopy));
    }
    
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> argsCopy;
        for (const auto& arg : param->getTypeArgs()) {
            auto argCopy = copyType(arg.get());
            if (!argCopy) return nullptr;
            argsCopy.push_back(std::move(argCopy));
        }
        return std::make_unique<ast::ParameterizedType>(
            loc, param->getBaseName(), std::move(argsCopy)
        );
    }
    
    if (auto* func = dynamic_cast<ast::FunctionType*>(type)) {
        std::vector<std::unique_ptr<ast::Type>> paramTypesCopy;
        for (const auto& paramType : func->getParamTypes()) {
            auto paramCopy = copyType(paramType.get());
            if (!paramCopy) return nullptr;
            paramTypesCopy.push_back(std::move(paramCopy));
        }
        auto returnCopy = copyType(func->getReturnType());
        if (!returnCopy) return nullptr;
        return std::make_unique<ast::FunctionType>(
            loc, std::move(paramTypesCopy), std::move(returnCopy), func->isInteraction()
        );
    }
    
    return nullptr;
}

std::string IRGenerator::getMonomorphizedName(const std::string& baseName,
                                               const std::vector<ast::Type*>& typeArgs) {
    std::string name = baseName;
    bool first = true;
    for (size_t i = 0; i < typeArgs.size(); ++i) {
        // Nat params ($nat:N, $nat_var:m, $nat_expr:...) are runtime-erased — skip them
        // so vecConcat<Int,2,3> and vecConcat<Int,5,7> both yield "vecConcat_Int".
        if (auto* g = dynamic_cast<ast::GenericType*>(typeArgs[i])) {
            if (g->getName().rfind("$nat", 0) == 0) continue;
        }
        name += first ? "_" : "_";
        first = false;
        if (auto* prim = dynamic_cast<ast::PrimitiveType*>(typeArgs[i])) {
            switch (prim->getKind()) {
                case ast::PrimitiveType::Kind::Int: name += "Int"; break;
                case ast::PrimitiveType::Kind::Float: name += "Float"; break;
                case ast::PrimitiveType::Kind::Bool: name += "Bool"; break;
                case ast::PrimitiveType::Kind::String: name += "String"; break;
                case ast::PrimitiveType::Kind::Char: name += "Char"; break;
                case ast::PrimitiveType::Kind::Unit: name += "Unit"; break;
                case ast::PrimitiveType::Kind::Null: name += "Null"; break;
                case ast::PrimitiveType::Kind::ArrayBuf: name += "ArrayBuf"; break;
            }
        } else if (auto* arr = dynamic_cast<ast::ArrayType*>(typeArgs[i])) {
            (void)arr;
            name += "Array";
        } else if (auto* rec = dynamic_cast<ast::RecordType*>(typeArgs[i])) {
            (void)rec;
            name += "Record";
        } else if (auto* param = dynamic_cast<ast::ParameterizedType*>(typeArgs[i])) {
            name += param->getBaseName();
        } else {
            name += "T" + std::to_string(i);
        }
    }
    return name;
}

llvm::Function* IRGenerator::monomorphizeFunction(ast::FunctionDecl* func,
                                                   const std::vector<ast::Type*>& typeArgs) {
    if (!func) {
        return nullptr;
    }
    
    // Check if we've already monomorphized this function with these type arguments
    std::string monoName = getMonomorphizedName(func->getName(), typeArgs);
    auto it = monomorphizedFunctions_.find(monoName);
    if (it != monomorphizedFunctions_.end()) {
        return it->second;
    }
    
    // Build substitution map from generic parameters to type arguments (Univ/PropSort params are erased)
    const auto& genericParams = func->getGenericParams();
    size_t nonErasedParamCount = 0;
    for (const auto& gp : genericParams)
        if (!gp.isUniv() && gp.kind != ast::GenericParamKind::PropSort) nonErasedParamCount++;
    if (nonErasedParamCount != typeArgs.size()) {
        errorReporter_.error(
            func->getLocation(),
            "Generic function '" + func->getName() + "' expects " +
            std::to_string(nonErasedParamCount) + " type arguments, got " +
            std::to_string(typeArgs.size())
        );
        return nullptr;
    }

    std::map<std::string, ast::Type*> substitutions;
    {
        size_t typeArgIdx = 0;
        for (const auto& gp : genericParams) {
            if (gp.isUniv() || gp.kind == ast::GenericParamKind::PropSort) continue;
            substitutions[gp.name] = typeArgs[typeArgIdx++];
        }
    }
    
    // Substitute types in function signature
    std::vector<std::unique_ptr<ast::Parameter>> substitutedParams;
    for (const auto& param : func->getParameters()) {
        auto subParamType = substituteType(param->getType(), substitutions);
        if (!subParamType) {
            errorReporter_.error(
                param->getLocation(),
                "Failed to substitute type for parameter: " + param->getName()
            );
            return nullptr;
        }
        substitutedParams.push_back(std::make_unique<ast::Parameter>(
            param->getLocation(), param->getName(), std::move(subParamType)
        ));
    }
    
    auto subReturnType = substituteType(func->getReturnType(), substitutions);
    if (!subReturnType) {
        errorReporter_.error(
            func->getLocation(),
            "Failed to substitute return type"
        );
        return nullptr;
    }
    
    // Convert substituted types to LLVM types
    std::vector<llvm::Type*> llvmParamTypes;
    for (const auto& param : substitutedParams) {
        llvm::Type* paramType = convertType(param->getType());
        if (!paramType) {
            return nullptr;
        }
        llvmParamTypes.push_back(paramType);
    }
    
    llvm::Type* llvmReturnType = convertType(subReturnType.get());
    if (!llvmReturnType) {
        return nullptr;
    }
    
    // Create function type
    llvm::FunctionType* funcType = llvm::FunctionType::get(llvmReturnType, llvmParamTypes, false);
    
    // Create function
    llvm::Function* monoFunc = llvm::Function::Create(
        funcType,
        llvm::Function::ExternalLinkage,
        monoName,
        module_.get()
    );
    
    // Cache the monomorphized function
    monomorphizedFunctions_[monoName] = monoFunc;
    
    return monoFunc;
}

void IRGenerator::generateMonomorphizedBody(ast::FunctionDecl* astFunc,
                                            const std::vector<ast::Type*>& typeArgs,
                                            llvm::Function* monoFunc) {
    size_t bodyNonUnivCount = 0;
    for (const auto& gp : astFunc->getGenericParams())
        if (!gp.isUniv() && gp.kind != ast::GenericParamKind::PropSort) bodyNonUnivCount++;
    if (!astFunc || !monoFunc || typeArgs.size() != bodyNonUnivCount) {
        return;
    }
    if (monoFunc->arg_size() != astFunc->getParameters().size()) {
        errorReporter_.error(
            astFunc->getLocation(),
            "Monomorphized function " + monoFunc->getName().str() + " has " +
            std::to_string(monoFunc->arg_size()) + " params but AST has " +
            std::to_string(astFunc->getParameters().size())
        );
        return;
    }
    generatingMonomorphized_.insert(monoFunc);
    std::map<std::string, ast::Type*> subst;
    {
        size_t typeArgIdx = 0;
        for (const auto& gp : astFunc->getGenericParams()) {
            if (gp.isUniv() || gp.kind == ast::GenericParamKind::PropSort) continue;
            subst[gp.name] = typeArgs[typeArgIdx++];
        }
    }
    std::map<std::string, ast::Type*>* savedSubst = currentTypeSubst_;
    currentTypeSubst_ = &subst;
    ast::FunctionDecl* savedDecl = currentFunctionDecl_;
    currentFunctionDecl_ = astFunc;

    // Save caller's context (enterFunction/exitFunction would corrupt it)
    llvm::Function* savedFunc = currentFunction_;
    llvm::BasicBlock* savedInsertBlock = builder_->GetInsertBlock();
    auto savedLocalVars = localVars_;
    auto savedLocalVarTypes = localVarTypes_;
    auto savedRefinementOverrides = refinementVarOverrides_;
    auto savedArrayMetadata = arrayMetadata_;
    auto savedRecordMetadata = recordMetadata_;
    auto savedCurrentFunctionVarDecls = currentFunctionVarDecls_;

    enterFunction(monoFunc);
    llvm::BasicBlock* entryBlock = llvm::BasicBlock::Create(context_, "entry", monoFunc);
    builder_->SetInsertPoint(entryBlock);

    auto createAlloca = [&](llvm::Type* ty, const std::string& name) -> llvm::AllocaInst* {
        return new llvm::AllocaInst(ty, 0, nullptr, llvm::Align(8), name, entryBlock);
    };

    unsigned idx = 0;
    for (auto& arg : monoFunc->args()) {
        if (idx < astFunc->getParameters().size()) {
            std::string paramName = astFunc->getParameters()[idx]->getName();
            ast::Parameter* paramNode = astFunc->getParameters()[idx].get();
            auto subParamType = substituteType(paramNode->getType(), subst);
            llvm::Type* astLlvmType = subParamType ? convertType(subParamType.get()) : nullptr;
            llvm::Type* paramType = arg.getType();
            // Use AST type for scalar params so we load from pointer when caller passed a slot (erased generic).
            if (astLlvmType && astLlvmType->isIntegerTy(64) && paramType->isPointerTy()) {
                paramType = astLlvmType;
            } else if (astLlvmType && (astLlvmType->isDoubleTy() || astLlvmType->isIntegerTy(1)) && paramType->isPointerTy()) {
                paramType = astLlvmType;
            }
            llvm::AllocaInst* alloca = createAlloca(paramType, paramName);
            llvm::Value* valueToStore = &arg;
            if (arg.getType()->isPointerTy() && paramType->isIntegerTy(64)) {
                valueToStore = builder_->CreateAlignedLoad(llvm::Type::getInt64Ty(context_), &arg, llvm::Align(8), paramName + ".load");
            } else if (arg.getType()->isPointerTy() && paramType->isDoubleTy()) {
                valueToStore = builder_->CreateAlignedLoad(llvm::Type::getDoubleTy(context_), &arg, llvm::Align(8), paramName + ".load");
            } else if (arg.getType()->isPointerTy() && paramType->isIntegerTy(1)) {
                valueToStore = builder_->CreateAlignedLoad(llvm::Type::getInt1Ty(context_), &arg, llvm::Align(1), paramName + ".load");
            }
            builder_->CreateAlignedStore(valueToStore, alloca, llvm::Align(8));
            setVariable(paramName, alloca, paramType);
            if (subParamType) {
                ast::RecordType* recType = dynamic_cast<ast::RecordType*>(subParamType.get());
                if (!recType && subParamType) {
                    if (auto* gen = dynamic_cast<ast::GenericType*>(subParamType.get())) {
                        auto tit = typeDeclsMap_.find(gen->getName());
                        if (tit != typeDeclsMap_.end() && tit->second)
                            recType = dynamic_cast<ast::RecordType*>(tit->second);
                    }
                }
                if (recType) {
                    llvm::Type* structTy = convertRecordType(recType);
                    llvm::StructType* st = llvm::dyn_cast<llvm::StructType>(structTy);
                    if (st) {
                        RecordMetadata meta;
                        meta.structType = st;
                        meta.alloca = alloca;
                        for (const auto& f : recType->getFields()) meta.fieldNames.push_back(f->getName());
                        recordMetadata_[alloca] = meta;
                        recordMetadata_[builder_->CreateBitCast(alloca, llvm::PointerType::get(context_, 0))] = meta;
                    }
                }
                // Register array metadata for Array/Vec parameters
                ast::Type* rawParamType = paramNode->getType();
                if (auto* arrType = dynamic_cast<ast::ArrayType*>(rawParamType)) {
                    llvm::Type* elemTy = convertType(arrType->getElementType());
                    if (!elemTy) elemTy = llvm::Type::getInt64Ty(context_);
                    ArrayMetadata ameta;
                    ameta.elementType = elemTy;
                    ameta.alloca = nullptr; ameta.size = 0; ameta.lengthAlloca = nullptr;
                    arrayMetadata_[alloca] = ameta;
                } else if (auto* subArr = dynamic_cast<ast::ArrayType*>(subParamType.get())) {
                    llvm::Type* elemTy = convertType(subArr->getElementType());
                    if (!elemTy) elemTy = llvm::Type::getInt64Ty(context_);
                    ArrayMetadata ameta;
                    ameta.elementType = elemTy;
                    ameta.alloca = nullptr; ameta.size = 0; ameta.lengthAlloca = nullptr;
                    arrayMetadata_[alloca] = ameta;
                } else if (auto* ptType = dynamic_cast<ast::ParameterizedType*>(rawParamType)) {
                    if ((ptType->getBaseName() == "Array" || ptType->getBaseName() == "Vec")
                        && !ptType->getTypeArgs().empty()) {
                        llvm::Type* elemTy = convertType(ptType->getTypeArgs()[0].get());
                        if (!elemTy) elemTy = llvm::Type::getInt64Ty(context_);
                        ArrayMetadata ameta;
                        ameta.elementType = elemTy;
                        ameta.alloca = nullptr; ameta.size = 0; ameta.lengthAlloca = nullptr;
                        arrayMetadata_[alloca] = ameta;
                    }
                } else if (auto* subPt = dynamic_cast<ast::ParameterizedType*>(subParamType.get())) {
                    if ((subPt->getBaseName() == "Array" || subPt->getBaseName() == "Vec")
                        && !subPt->getTypeArgs().empty()) {
                        llvm::Type* elemTy = convertType(subPt->getTypeArgs()[0].get());
                        if (!elemTy) elemTy = llvm::Type::getInt64Ty(context_);
                        ArrayMetadata ameta;
                        ameta.elementType = elemTy;
                        ameta.alloca = nullptr; ameta.size = 0; ameta.lengthAlloca = nullptr;
                        arrayMetadata_[alloca] = ameta;
                    }
                }
            }
        }
        idx++;
    }

    std::vector<ast::Parameter*> paramPtrs;
    for (const auto& p : astFunc->getParameters()) {
        paramPtrs.push_back(p.get());
    }
    emitRefinementChecksForParams(paramPtrs, monoFunc, entryBlock);

    llvm::Type* returnType = monoFunc->getReturnType();
    const auto& bodyStmts = astFunc->getBody();
    for (size_t si = 0; si < bodyStmts.size(); ++si) {
        // Stop generating once the current block already has a terminator
        // (e.g., after a return inside an if-expression branch).
        if (bbHasTerminator(builder_->GetInsertBlock())) break;
        generateStatement(bodyStmts[si].get());
    }

    // Add fallback return only if the current insertion block has no terminator.
    if (!bbHasTerminator(builder_->GetInsertBlock())) {
        if (returnType->isVoidTy()) {
            builder_->CreateRetVoid();
        } else {
            if (returnType->isIntegerTy(64)) {
                builder_->CreateRet(llvm::ConstantInt::get(context_, llvm::APInt(64, 0, true)));
            } else if (returnType->isDoubleTy()) {
                builder_->CreateRet(llvm::ConstantFP::get(context_, llvm::APFloat(0.0)));
            } else if (returnType->isIntegerTy(1)) {
                builder_->CreateRet(llvm::ConstantInt::get(context_, llvm::APInt(1, 0)));
            } else {
                builder_->CreateRet(llvm::Constant::getNullValue(returnType));
            }
        }
    }

    currentFunctionDecl_ = savedDecl;
    currentTypeSubst_ = savedSubst;
    generatingMonomorphized_.erase(monoFunc);

    // Restore caller's context (exitFunction would have cleared it)
    currentFunction_ = savedFunc;
    if (savedInsertBlock) {
        builder_->SetInsertPoint(savedInsertBlock);
    }
    localVars_ = std::move(savedLocalVars);
    localVarTypes_ = std::move(savedLocalVarTypes);
    refinementVarOverrides_ = std::move(savedRefinementOverrides);
    arrayMetadata_ = std::move(savedArrayMetadata);
    recordMetadata_ = std::move(savedRecordMetadata);
    currentFunctionVarDecls_ = std::move(savedCurrentFunctionVarDecls);
}

void IRGenerator::visitImportDecl(ast::ImportDecl* node) {
    if (!node) {
        return;
    }
    
    // Import declarations are handled during semantic analysis (module resolution)
    // During IR generation, we generate external declarations for imported symbols
    
    std::string moduleName = node->getModuleName();
    ast::ImportDecl::ImportKind kind = node->getKind();
    
    // If we have a module resolver, look up the module and generate external declarations
    if (moduleResolver_) {
        // Get the imported module
        ast::Program* importedModule = moduleResolver_->getModule(moduleName);
        
        if (importedModule) {
            // Generate external declarations based on import kind
            if (kind == ast::ImportDecl::ImportKind::All) {
                // Only create ExternalLinkage declarations for exported symbols.
                // Non-exported helpers have InternalLinkage in their module's IR; creating
                // an ExternalLinkage declaration here would leave the symbol unresolved after
                // llvm::Linker::linkInModule merges the module (internal symbols can't satisfy
                // external references in the destination module).
                for (const auto& func : importedModule->getFunctions()) {
                    if (func && func->isExported()) generateExternalDeclaration(func->getName(), moduleName);
                }
                for (const auto& interaction : importedModule->getInteractions()) {
                    if (interaction && interaction->isExported()) generateExternalDeclaration(interaction->getName(), moduleName);
                }
            } else if (kind == ast::ImportDecl::ImportKind::Specific) {
                // Import specific symbols
                for (const auto& symbolName : node->getSymbols()) {
                    generateExternalDeclaration(symbolName, moduleName);
                }
            } else {
                // Default import - import module namespace
                // This would typically import the module as a namespace
                // For now, we'll import all exported symbols
                std::vector<std::string> exportedSymbols = moduleResolver_->getExportedSymbols(moduleName);
                for (const auto& symbolName : exportedSymbols) {
                    generateExternalDeclaration(symbolName, moduleName);
                }
            }
        }
    }
    
}

void IRGenerator::generateExternalDeclaration(const std::string& symbolName, const std::string& moduleName) {
    // Math and Date are stdlib: calls resolve to first_* / first_date_* via getStdlibSig; no external decl needed.
    if (moduleName == "Math" || moduleName == "Date") {
        return;
    }
    // Generate an external function declaration
    // This allows the current module to call functions from the imported module
    if (module_->getFunction(symbolName)) {
        return; // Already declared
    }
    
    // Look up actual function signature from imported module
    if (!moduleResolver_) {
        // No module resolver, create placeholder
        std::vector<llvm::Type*> paramTypes;
        llvm::Type* returnType = llvm::Type::getInt64Ty(context_);
        llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);
        llvm::Function::Create(
            funcType,
            llvm::Function::ExternalLinkage,
            symbolName,
            module_.get()
        );
        return;
    }
    
    // Try to find function in imported module
    ast::FunctionDecl* funcDecl = moduleResolver_->getFunction(moduleName, symbolName);
    if (funcDecl) {
        // Convert parameter types
        std::vector<llvm::Type*> paramTypes;
        for (const auto& param : funcDecl->getParameters()) {
            llvm::Type* paramType = convertType(param->getType());
            if (!paramType) {
                errorReporter_.error(
                    SourceLocation(1, 1, "unknown"),
                    "Failed to convert parameter type for imported function: " + symbolName
                );
                return;
            }
            paramTypes.push_back(paramType);
        }
        
        // Convert return type
        llvm::Type* returnType = convertType(funcDecl->getReturnType());
        if (!returnType) {
            errorReporter_.error(
                SourceLocation(1, 1, "unknown"),
                "Failed to convert return type for imported function: " + symbolName
            );
            return;
        }
        
        // Create function type and external declaration
        llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);
        llvm::Function::Create(
            funcType,
            llvm::Function::ExternalLinkage,
            symbolName,
            module_.get()
        );
        return;
    }
    
    // Try to find interaction in imported module
    ast::InteractionDecl* interactionDecl = moduleResolver_->getInteraction(moduleName, symbolName);
    if (interactionDecl) {
        // Convert parameter types
        std::vector<llvm::Type*> paramTypes;
        for (const auto& param : interactionDecl->getParameters()) {
            llvm::Type* paramType = convertType(param->getType());
            if (!paramType) {
                errorReporter_.error(
                    SourceLocation(1, 1, "unknown"),
                    "Failed to convert parameter type for imported interaction: " + symbolName
                );
                return;
            }
            paramTypes.push_back(paramType);
        }
        
        // Convert return type
        llvm::Type* returnType = convertType(interactionDecl->getReturnType());
        if (!returnType) {
            errorReporter_.error(
                SourceLocation(1, 1, "unknown"),
                "Failed to convert return type for imported interaction: " + symbolName
            );
            return;
        }
        
        // Create function type and external declaration
        llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);
        llvm::Function::Create(
            funcType,
            llvm::Function::ExternalLinkage,
            symbolName,
            module_.get()
        );
        return;
    }
    
    // Symbol not found, create placeholder
    std::vector<llvm::Type*> paramTypes;
    llvm::Type* returnType = llvm::Type::getInt64Ty(context_);
    llvm::FunctionType* funcType = llvm::FunctionType::get(returnType, paramTypes, false);
    llvm::Function::Create(
        funcType,
        llvm::Function::ExternalLinkage,
        symbolName,
        module_.get()
    );
}

void IRGenerator::visitTypeDecl(ast::TypeDecl* node) {
    if (!node) {
        return;
    }

    // Type declarations typically don't generate IR directly
    // They define types that are used by other declarations
    // The type information is used during IR generation for other nodes

    // For exported types, we may need to generate type metadata
    // For now, type declarations are handled during semantic analysis
}

void IRGenerator::visitImplementationDecl(ast::ImplementationDecl* node) {
    if (!node) return;
    // Extract type name from typeArgs[0].
    const auto& typeArgs = node->getTypeArgs();
    if (typeArgs.empty() || !typeArgs[0]) return;
    ast::Type* typeArg = typeArgs[0].get();
    std::string typeName;
    if (auto* gt = dynamic_cast<ast::GenericType*>(typeArg)) {
        typeName = gt->getName();
    } else if (auto* pt = dynamic_cast<ast::PrimitiveType*>(typeArg)) {
        switch (pt->getKind()) {
            case ast::PrimitiveType::Kind::Int:    typeName = "Int"; break;
            case ast::PrimitiveType::Kind::Float:  typeName = "Float"; break;
            case ast::PrimitiveType::Kind::Bool:   typeName = "Bool"; break;
            case ast::PrimitiveType::Kind::String: typeName = "String"; break;
            case ast::PrimitiveType::Kind::Char:   typeName = "Char"; break;
            default: typeName = "Unit"; break;
        }
    } else if (auto* pt2 = dynamic_cast<ast::ParameterizedType*>(typeArg)) {
        typeName = pt2->getBaseName();
    }
    if (typeName.empty()) return;

    for (const auto& member : node->getMembers()) {
        if (!member || !member->getValue()) continue;
        // Only generate functions for lambda values; VariableExpr members point to
        // existing named functions that dispatch already resolves via the type checker.
        auto* lambda = dynamic_cast<ast::LambdaExpr*>(member->getValue());
        if (!lambda) continue;
        std::string funcName = member->getName() + "_" + typeName;
        // Skip if already DEFINED (not just declared) — e.g. from a #derive pass.
        llvm::Function* existing = module_->getFunction(funcName);
        if (existing && !existing->isDeclaration()) continue;
        // Generate as a plain function (no captures for interface methods).
        llvm::Function* func = generateClosureFunction(lambda, {});
        if (func) {
            func->setName(funcName);
            // If LLVM created an external declaration earlier (from the call site),
            // replace all uses with the new definition and erase the declaration.
            if (existing && existing != func) {
                existing->replaceAllUsesWith(func);
                existing->eraseFromParent();
            }
        }
    }
}

void IRGenerator::buildConstructorIndexMap(ast::Program* program) {
    if (!program) return;
    for (const auto& typeDecl : program->getTypeDecls()) {
        if (!typeDecl || !typeDecl->getType()) continue;
        registerADTFromType(typeDecl->getType());
    }
    // Also register ADTs from typeDeclsMap_ (in case program order or structure differs)
    for (const auto& kv : typeDeclsMap_) {
        if (kv.second) registerADTFromType(kv.second);
    }
    for (const auto& func : program->getFunctions()) {
        if (!func) continue;
        for (const auto& param : func->getParameters()) {
            if (param && param->getType()) registerADTFromType(param->getType());
        }
        if (func->getReturnType()) registerADTFromType(func->getReturnType());
        for (const auto& stmt : func->getBody()) {
            if (stmt) collectTypesFromStmt(stmt.get());
        }
    }
    for (const auto& interaction : program->getInteractions()) {
        if (!interaction) continue;
        for (const auto& param : interaction->getParameters()) {
            if (param && param->getType()) registerADTFromType(param->getType());
        }
        if (interaction->getReturnType()) registerADTFromType(interaction->getReturnType());
        for (const auto& stmt : interaction->getBody()) {
            if (stmt) collectTypesFromStmt(stmt.get());
        }
    }
}

void IRGenerator::registerADTFromType(ast::Type* type) {
    if (!type) return;
    if (auto* adt = dynamic_cast<ast::ADTType*>(type)) {
        const auto& constructors = adt->getConstructors();
        for (size_t i = 0; i < constructors.size(); ++i) {
            const std::string& name = constructors[i]->getName();
            if (constructorIndexMap_.find(name) == constructorIndexMap_.end()) {
                constructorIndexMap_[name] = std::make_pair(adt, nextConstructorTag_++);
            }
        }
        return;
    }
    if (auto* arr = dynamic_cast<ast::ArrayType*>(type)) {
        if (arr->getElementType()) registerADTFromType(arr->getElementType());
        return;
    }
    if (auto* rec = dynamic_cast<ast::RecordType*>(type)) {
        for (const auto& field : rec->getFields()) {
            if (field && field->getType()) registerADTFromType(field->getType());
        }
        return;
    }
    if (auto* param = dynamic_cast<ast::ParameterizedType*>(type)) {
        // Register the base type's ADT if it's a named type (e.g. List<Int> -> register List's Cons/Nil)
        auto it = typeDeclsMap_.find(param->getBaseName());
        if (it != typeDeclsMap_.end() && it->second)
            registerADTFromType(it->second);
        for (const auto& arg : param->getTypeArgs()) {
            if (arg) registerADTFromType(arg.get());
        }
        return;
    }
    if (auto* ref = dynamic_cast<ast::RefinementType*>(type)) {
        if (ref->getBaseType()) registerADTFromType(ref->getBaseType());
        return;
    }
    if (auto* idx = dynamic_cast<ast::IndexedType*>(type)) {
        if (idx->getBaseType()) registerADTFromType(idx->getBaseType());
        return;
    }
    if (auto* pi = dynamic_cast<ast::DependentFunctionType*>(type)) {
        if (pi->getParamType()) registerADTFromType(pi->getParamType());
        if (pi->getReturnType()) registerADTFromType(pi->getReturnType());
        return;
    }
    if (auto* sigma = dynamic_cast<ast::DependentPairType*>(type)) {
        if (sigma->getVarType()) registerADTFromType(sigma->getVarType());
        if (sigma->getBodyType()) registerADTFromType(sigma->getBodyType());
        return;
    }
    if (auto* forall = dynamic_cast<ast::ForallType*>(type)) {
        if (forall->getBodyType()) registerADTFromType(forall->getBodyType());
        return;
    }
    if (auto* ex = dynamic_cast<ast::ExistentialType*>(type)) {
        if (ex->getVarType()) registerADTFromType(ex->getVarType());
        if (ex->getBodyType()) registerADTFromType(ex->getBodyType());
        return;
    }
    if (auto* func = dynamic_cast<ast::FunctionType*>(type)) {
        if (func->getReturnType()) registerADTFromType(func->getReturnType());
        for (const auto& pt : func->getParamTypes()) {
            if (pt) registerADTFromType(pt.get());
        }
        return;
    }
}

void IRGenerator::collectTypesFromStmt(ast::Stmt* stmt) {
    if (!stmt) return;
    if (auto* varDecl = dynamic_cast<ast::VariableDecl*>(stmt)) {
        if (varDecl->getType()) registerADTFromType(varDecl->getType());
        return;
    }
    if (auto* exprStmt = dynamic_cast<ast::ExprStmt*>(stmt)) {
        (void)exprStmt;
        return;
    }
    if (auto* retStmt = dynamic_cast<ast::ReturnStmt*>(stmt)) {
        (void)retStmt;
        return;
    }
    if (auto* selectStmt = dynamic_cast<ast::SelectStmt*>(stmt)) {
        for (const auto& branch : selectStmt->getBranches()) {
            if (branch && branch->getStatement()) collectTypesFromStmt(branch->getStatement());
        }
        return;
    }
    if (auto* ifStmt = dynamic_cast<ast::IfStmt*>(stmt)) {
        if (ifStmt->getThenBranch()) collectTypesFromStmt(ifStmt->getThenBranch());
        if (ifStmt->getElseBranch()) collectTypesFromStmt(ifStmt->getElseBranch());
        return;
    }
    if (auto* forIn = dynamic_cast<ast::ForInStmt*>(stmt)) {
        for (const auto& s : forIn->getBody()) {
            if (s) collectTypesFromStmt(s.get());
        }
        return;
    }
}

std::pair<ast::ADTType*, size_t> IRGenerator::getConstructorIndex(const std::string& name) const {
    auto it = constructorIndexMap_.find(name);
    if (it != constructorIndexMap_.end()) return it->second;
    // Fallback: find an ADT in typeDeclsMap_ that has a constructor with this name (e.g. Shape has Circle)
    for (const auto& kv : typeDeclsMap_) {
        if (!kv.second) continue;
        auto* adt = dynamic_cast<ast::ADTType*>(kv.second);
        if (!adt) continue;
        for (size_t i = 0; i < adt->getConstructors().size(); ++i) {
            const auto& c = adt->getConstructors()[i];
            if (c && c->getName() == name) {
                size_t tag = static_cast<size_t>(i);
                return {adt, tag};
            }
        }
    }
    // Unknown constructor: deterministic tag per name so different names never collide
    size_t tag = std::hash<std::string>{}(name) % 1024;
    return {nullptr, tag};
}

llvm::Value* IRGenerator::createOptionNoneAsType(llvm::Type* resultType) {
    if (!resultType->isPointerTy() || !currentFunction_) return nullptr;
    auto [optAdt, noneTag] = getConstructorIndex("None");
    (void)optAdt;
    llvm::Type* tagType = llvm::Type::getInt64Ty(context_);
    llvm::StructType* noneType = createStructTypeSafe(context_, {tagType});
    const llvm::DataLayout& DL = module_->getDataLayout();
    uint64_t sz = DL.getTypeAllocSize(noneType);
    llvm::Value* rawPtr = builder_->CreateCall(
        getOrCreateFirstAlloc(),
        {llvm::ConstantInt::get(llvm::Type::getInt64Ty(context_), static_cast<uint64_t>(sz))},
        "option_none_if");
    llvm::Value* structPtr = builder_->CreateBitCast(rawPtr, llvm::PointerType::get(context_, 0), "noneptr");
    llvm::Value* tagGep = builder_->CreateStructGEP(noneType, builder_->CreateBitCast(structPtr, llvm::PointerType::get(context_, 0)), 0, "tag");
    builder_->CreateAlignedStore(llvm::ConstantInt::get(context_, llvm::APInt(64, noneTag)), tagGep, llvm::Align(8));
    return builder_->CreateBitCast(rawPtr, resultType, "option_none_val");
}

} // namespace ir
} // namespace first
