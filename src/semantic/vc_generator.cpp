#include "first/semantic/vc_generator.h"
#include "first/ast/statements.h"
#include <memory>
#include <string>

namespace first {
namespace semantic {

VCGenerator::VCGenerator(ErrorReporter& reporter, bool strictSpecs)
    : reporter_(reporter), strictSpecs_(strictSpecs) {}

void VCGenerator::run(ast::Program& program) {
    // Phase 1: pure functions.
    std::vector<ast::FunctionDecl*> specFuncs;
    for (const auto& f : program.getFunctions()) {
        if (f && !f->isTheorem() && f->hasSpecs() && !f->getEnsures().empty())
            specFuncs.push_back(f.get());
    }
    for (auto* func : specFuncs)
        generateVC(program, func);

    // Phase 2: interactions with specs.
    std::vector<ast::InteractionDecl*> specInteractions;
    for (const auto& d : program.getInteractions()) {
        if (d && d->hasSpecs() && !d->getEnsures().empty())
            specInteractions.push_back(d.get());
    }
    for (auto* d : specInteractions)
        generateInteractionVC(program, d);
}

std::unique_ptr<ast::Type> VCGenerator::cloneType(const ast::Type* t) {
    if (!t) return nullptr;
    if (auto* p = dynamic_cast<const ast::PrimitiveType*>(t))
        return std::make_unique<ast::PrimitiveType>(p->getLocation(), p->getKind());
    if (auto* g = dynamic_cast<const ast::GenericType*>(t))
        return std::make_unique<ast::GenericType>(g->getLocation(), g->getName());
    if (auto* ar = dynamic_cast<const ast::ArrayType*>(t)) {
        auto elem = cloneType(ar->getElementType());
        if (!elem) return nullptr;
        return std::make_unique<ast::ArrayType>(ar->getLocation(), std::move(elem));
    }
    if (auto* pt = dynamic_cast<const ast::ParameterizedType*>(t)) {
        std::vector<std::unique_ptr<ast::Type>> args;
        for (const auto& a : pt->getTypeArgs()) {
            auto ca = cloneType(a.get());
            if (!ca) return nullptr;
            args.push_back(std::move(ca));
        }
        return std::make_unique<ast::ParameterizedType>(pt->getLocation(), pt->getBaseName(), std::move(args));
    }
    if (auto* eq = dynamic_cast<const ast::EqType*>(t)) {
        // Clone by sharing the existing shared_ptrs
        return std::make_unique<ast::EqType>(eq->getLocation(), eq->getLhsShared(), eq->getRhsShared());
    }
    // Unsupported type — fall back to a GenericType placeholder
    return std::make_unique<ast::GenericType>(t->getLocation(), "_");
}

std::unique_ptr<ast::Expr> VCGenerator::cloneExpr(
    const ast::Expr* e,
    const std::string& funcName,
    const std::vector<std::unique_ptr<ast::Parameter>>* params,
    const SourceLocation& callLoc,
    bool substituteResult)
{
    if (!e) return nullptr;

    if (auto* v = dynamic_cast<const ast::VariableExpr*>(e)) {
        if (substituteResult && v->getName() == "result" && params) {
            std::vector<std::unique_ptr<ast::Expr>> args;
            for (const auto& p : *params)
                args.push_back(std::make_unique<ast::VariableExpr>(callLoc, p->getName()));
            return std::make_unique<ast::FunctionCallExpr>(callLoc, funcName, std::move(args));
        }
        return std::make_unique<ast::VariableExpr>(v->getLocation(), v->getName());
    }

    if (auto* lit = dynamic_cast<const ast::LiteralExpr*>(e))
        return std::make_unique<ast::LiteralExpr>(lit->getLocation(), lit->getType(), lit->getValue());

    if (auto* bin = dynamic_cast<const ast::BinaryExpr*>(e)) {
        auto l = cloneExpr(bin->getLeft(), funcName, params, callLoc, substituteResult);
        auto r = cloneExpr(bin->getRight(), funcName, params, callLoc, substituteResult);
        if (!l || !r) return nullptr;
        return std::make_unique<ast::BinaryExpr>(bin->getLocation(), bin->getOp(), std::move(l), std::move(r));
    }

    if (auto* un = dynamic_cast<const ast::UnaryExpr*>(e)) {
        auto op = cloneExpr(un->getOperand(), funcName, params, callLoc, substituteResult);
        if (!op) return nullptr;
        return std::make_unique<ast::UnaryExpr>(un->getLocation(), un->getOp(), std::move(op));
    }

    if (auto* call = dynamic_cast<const ast::FunctionCallExpr*>(e)) {
        std::vector<std::unique_ptr<ast::Expr>> args;
        for (const auto& a : call->getArgs()) {
            auto ca = cloneExpr(a.get(), funcName, params, callLoc, substituteResult);
            if (!ca) return nullptr;
            args.push_back(std::move(ca));
        }
        return std::make_unique<ast::FunctionCallExpr>(call->getLocation(), call->getName(), std::move(args));
    }

    if (auto* ctor = dynamic_cast<const ast::ConstructorExpr*>(e)) {
        std::vector<std::unique_ptr<ast::Expr>> args;
        for (const auto& a : ctor->getArguments()) {
            auto ca = cloneExpr(a.get(), funcName, params, callLoc, substituteResult);
            if (!ca) return nullptr;
            args.push_back(std::move(ca));
        }
        return std::make_unique<ast::ConstructorExpr>(ctor->getLocation(), ctor->getConstructorName(), std::move(args));
    }

    if (auto* fa = dynamic_cast<const ast::FieldAccessExpr*>(e)) {
        auto rec = cloneExpr(fa->getRecord(), funcName, params, callLoc, substituteResult);
        if (!rec) return nullptr;
        return std::make_unique<ast::FieldAccessExpr>(fa->getLocation(), std::move(rec), fa->getFieldName());
    }

    if (auto* ife = dynamic_cast<const ast::IfExpr*>(e)) {
        auto cond = cloneExpr(ife->getCondition(), funcName, params, callLoc, substituteResult);
        auto then = cloneExpr(ife->getThenBranch(), funcName, params, callLoc, substituteResult);
        auto els  = cloneExpr(ife->getElseBranch(), funcName, params, callLoc, substituteResult);
        if (!cond || !then || !els) return nullptr;
        return std::make_unique<ast::IfExpr>(ife->getLocation(), std::move(cond), std::move(then), std::move(els));
    }

    // Unsupported — signal failure
    return nullptr;
}

void VCGenerator::generateVC(ast::Program& program, ast::FunctionDecl* func) {
    const auto& reqs = func->getRequires();
    const auto& enss = func->getEnsures();
    SourceLocation loc = func->getLocation();
    std::string specName = func->getName() + "__spec";

    // If the user already wrote their own __spec theorem, honour it — no sorry generated.
    for (const auto& f : program.getFunctions()) {
        if (f && f->getName() == specName && f->isTheorem())
            return;
    }

    // Build spec theorem parameters: original params + one h_req_i per requires clause
    std::vector<std::unique_ptr<ast::Parameter>> specParams;
    for (const auto& p : func->getParameters()) {
        auto ty = cloneType(p->getType());
        if (!ty) {
            reporter_.warning(loc, "Skipping VC generation for '" + func->getName() +
                "': cannot clone parameter type");
            return;
        }
        specParams.push_back(std::make_unique<ast::Parameter>(p->getLocation(), p->getName(), std::move(ty)));
    }

    for (size_t i = 0; i < reqs.size(); ++i) {
        std::string hName = "h_req_" + std::to_string(i);
        auto reqClone = cloneExpr(reqs[i].expr.get(), "", nullptr, loc, false);
        if (!reqClone) {
            reporter_.warning(reqs[i].loc, "Skipping VC generation for '" + func->getName() +
                "': cannot clone requires expression");
            return;
        }
        auto trueExpr  = std::make_shared<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Bool, "true");
        auto reqShared = std::shared_ptr<ast::Expr>(reqClone.release());
        auto eqTy = std::make_unique<ast::EqType>(loc, reqShared, trueExpr);
        specParams.push_back(std::make_unique<ast::Parameter>(loc, hName, std::move(eqTy)));
    }

    // Build return type: Eq(ens_subst, true) or And<Eq(e1,true), And<Eq(e2,true), ...>>
    const auto* paramsPtr = &func->getParameters();
    std::vector<std::unique_ptr<ast::Type>> ensTypes;
    for (const auto& ens : enss) {
        auto ensClone = cloneExpr(ens.expr.get(), func->getName(), paramsPtr, loc, true);
        if (!ensClone) {
            reporter_.warning(ens.loc, "Skipping VC generation for '" + func->getName() +
                "': cannot clone ensures expression");
            return;
        }
        auto trueExpr  = std::make_shared<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Bool, "true");
        auto ensShared = std::shared_ptr<ast::Expr>(ensClone.release());
        ensTypes.push_back(std::make_unique<ast::EqType>(loc, ensShared, trueExpr));
    }

    std::unique_ptr<ast::Type> retType;
    if (ensTypes.size() == 1) {
        retType = std::move(ensTypes[0]);
    } else {
        // Right-associate: And<Eq(e1,true), And<Eq(e2,true), ...>>
        retType = std::move(ensTypes.back());
        ensTypes.pop_back();
        while (!ensTypes.empty()) {
            std::vector<std::unique_ptr<ast::Type>> andArgs;
            andArgs.push_back(std::move(ensTypes.back()));
            andArgs.push_back(std::move(retType));
            retType = std::make_unique<ast::ParameterizedType>(loc, "And", std::move(andArgs));
            ensTypes.pop_back();
        }
    }

    // Build body: return by { sorry; }
    ast::TacticNode sorryTac;
    sorryTac.kind = ast::TacticNode::Kind::Sorry;
    sorryTac.loc  = loc;
    std::vector<ast::TacticNode> tactics;
    tactics.push_back(std::move(sorryTac));
    auto tacBlock = std::make_unique<ast::TacticBlockExpr>(loc, std::move(tactics));
    std::vector<std::unique_ptr<ast::Stmt>> body;
    body.push_back(std::make_unique<ast::ReturnStmt>(loc, std::move(tacBlock)));

    auto theorem = std::make_unique<ast::FunctionDecl>(
        loc, specName,
        std::vector<ast::GenericParam>{},
        std::move(specParams),
        std::move(retType),
        std::move(body),
        /*exported=*/false);
    theorem->setTheorem(true);

    if (strictSpecs_)
        reporter_.error(loc, "Unverified spec for '" + func->getName() +
            "': implement theorem " + specName + " to discharge this obligation (--strict-specs)");
    else
        reporter_.warning(loc, "Unverified spec for '" + func->getName() +
            "': implement theorem " + specName + " to discharge this obligation");

    program.addFunction(std::move(theorem));
}

void VCGenerator::generateInteractionVC(ast::Program& program, ast::InteractionDecl* decl) {
    const auto& reqs = decl->getRequires();
    const auto& enss = decl->getEnsures();
    SourceLocation loc = decl->getLocation();
    std::string specName = decl->getName() + "__spec";

    // If the user already wrote their own __spec theorem, honour it — no sorry generated.
    for (const auto& f : program.getFunctions()) {
        if (f && f->getName() == specName && f->isTheorem())
            return;
    }

    // Find State<S> type arg, if any.
    std::string stateTypeName;
    for (const auto& ref : decl->getTypedEffectRow()) {
        if (ref.name == "State" && !ref.typeArg.empty()) {
            stateTypeName = ref.typeArg;
            break;
        }
    }

    // Build spec parameters: original params, then (if State effect) old_state + state.
    std::vector<std::unique_ptr<ast::Parameter>> specParams;
    for (const auto& p : decl->getParameters()) {
        auto ty = cloneType(p->getType());
        if (!ty) {
            reporter_.warning(loc, "Skipping VC generation for '" + decl->getName() +
                "': cannot clone parameter type");
            return;
        }
        specParams.push_back(std::make_unique<ast::Parameter>(p->getLocation(), p->getName(), std::move(ty)));
    }

    if (!stateTypeName.empty()) {
        // old_state: StateType
        auto oldStateTy = std::make_unique<ast::GenericType>(loc, stateTypeName);
        specParams.push_back(std::make_unique<ast::Parameter>(loc, "old_state", std::move(oldStateTy)));
        // state: StateType
        auto stateTy = std::make_unique<ast::GenericType>(loc, stateTypeName);
        specParams.push_back(std::make_unique<ast::Parameter>(loc, "state", std::move(stateTy)));
    }

    // h_req_i parameters.
    for (size_t i = 0; i < reqs.size(); ++i) {
        std::string hName = "h_req_" + std::to_string(i);
        auto reqClone = cloneExpr(reqs[i].expr.get(), "", nullptr, loc, false);
        if (!reqClone) {
            reporter_.warning(reqs[i].loc, "Skipping VC generation for '" + decl->getName() +
                "': cannot clone requires expression");
            return;
        }
        auto trueExpr  = std::make_shared<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Bool, "true");
        auto reqShared = std::shared_ptr<ast::Expr>(reqClone.release());
        auto eqTy = std::make_unique<ast::EqType>(loc, reqShared, trueExpr);
        specParams.push_back(std::make_unique<ast::Parameter>(loc, hName, std::move(eqTy)));
    }

    // Return type: Eq(ens_subst, true) — substitute 'result' with decl->getName()(params).
    const auto* paramsPtr = &decl->getParameters();
    std::vector<std::unique_ptr<ast::Type>> ensTypes;
    for (const auto& ens : enss) {
        auto ensClone = cloneExpr(ens.expr.get(), decl->getName(), paramsPtr, loc, true);
        if (!ensClone) {
            reporter_.warning(ens.loc, "Skipping VC generation for '" + decl->getName() +
                "': cannot clone ensures expression");
            return;
        }
        auto trueExpr  = std::make_shared<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Bool, "true");
        auto ensShared = std::shared_ptr<ast::Expr>(ensClone.release());
        ensTypes.push_back(std::make_unique<ast::EqType>(loc, ensShared, trueExpr));
    }

    std::unique_ptr<ast::Type> retType;
    if (ensTypes.size() == 1) {
        retType = std::move(ensTypes[0]);
    } else {
        retType = std::move(ensTypes.back());
        ensTypes.pop_back();
        while (!ensTypes.empty()) {
            std::vector<std::unique_ptr<ast::Type>> andArgs;
            andArgs.push_back(std::move(ensTypes.back()));
            andArgs.push_back(std::move(retType));
            retType = std::make_unique<ast::ParameterizedType>(loc, "And", std::move(andArgs));
            ensTypes.pop_back();
        }
    }

    // Build body: return by { sorry; }
    ast::TacticNode sorryTac;
    sorryTac.kind = ast::TacticNode::Kind::Sorry;
    sorryTac.loc  = loc;
    std::vector<ast::TacticNode> tactics;
    tactics.push_back(std::move(sorryTac));
    auto tacBlock = std::make_unique<ast::TacticBlockExpr>(loc, std::move(tactics));
    std::vector<std::unique_ptr<ast::Stmt>> body;
    body.push_back(std::make_unique<ast::ReturnStmt>(loc, std::move(tacBlock)));

    auto theorem = std::make_unique<ast::FunctionDecl>(
        loc, specName,
        std::vector<ast::GenericParam>{},
        std::move(specParams),
        std::move(retType),
        std::move(body),
        /*exported=*/false);
    theorem->setTheorem(true);

    if (strictSpecs_)
        reporter_.error(loc, "Unverified spec for '" + decl->getName() +
            "': implement theorem " + specName + " to discharge this obligation (--strict-specs)");
    else
        reporter_.warning(loc, "Unverified spec for '" + decl->getName() +
            "': implement theorem " + specName + " to discharge this obligation");

    program.addFunction(std::move(theorem));
}

} // namespace semantic
} // namespace first
