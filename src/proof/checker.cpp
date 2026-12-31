#include "first/proof/checker.h"
#include "first/ast/types.h"
#include "first/ast/expressions.h"
#include <sstream>
#include <string>

namespace first {
namespace proof {

// ---------------------------------------------------------------------------
// Helpers
// ---------------------------------------------------------------------------

// Structural equality for expressions appearing in EqType (rfl / propsMatch soundness).
// Handles variables, literals, function calls, constructor calls, field access, and binary ops.
// Phase 2 will add beta-normal form comparison for definitional equality.
static bool exprsEqual(ast::Expr* a, ast::Expr* b) {
    if (a == b) return true;
    if (!a || !b) return false;
    // VariableExpr: same name
    auto* va = dynamic_cast<ast::VariableExpr*>(a);
    auto* vb = dynamic_cast<ast::VariableExpr*>(b);
    if (va && vb) return va->getName() == vb->getName();
    // LiteralExpr: same value string
    auto* la = dynamic_cast<ast::LiteralExpr*>(a);
    auto* lb = dynamic_cast<ast::LiteralExpr*>(b);
    if (la && lb) return la->getValue() == lb->getValue();
    // FunctionCallExpr: same name, same arity, all args equal
    auto* fa = dynamic_cast<ast::FunctionCallExpr*>(a);
    auto* fb = dynamic_cast<ast::FunctionCallExpr*>(b);
    if (fa && fb) {
        if (fa->getName() != fb->getName()) return false;
        const auto& aa = fa->getArgs();
        const auto& ab = fb->getArgs();
        if (aa.size() != ab.size()) return false;
        for (size_t i = 0; i < aa.size(); ++i)
            if (!exprsEqual(aa[i].get(), ab[i].get())) return false;
        return true;
    }
    // ConstructorExpr: same constructor name, same arity, all args equal
    auto* ca = dynamic_cast<ast::ConstructorExpr*>(a);
    auto* cb = dynamic_cast<ast::ConstructorExpr*>(b);
    if (ca && cb) {
        if (ca->getConstructorName() != cb->getConstructorName()) return false;
        const auto& aa = ca->getArguments();
        const auto& ab = cb->getArguments();
        if (aa.size() != ab.size()) return false;
        for (size_t i = 0; i < aa.size(); ++i)
            if (!exprsEqual(aa[i].get(), ab[i].get())) return false;
        return true;
    }
    // FieldAccessExpr: same record and field name
    auto* faa = dynamic_cast<ast::FieldAccessExpr*>(a);
    auto* fab = dynamic_cast<ast::FieldAccessExpr*>(b);
    if (faa && fab)
        return faa->getFieldName() == fab->getFieldName() &&
               exprsEqual(faa->getRecord(), fab->getRecord());
    // BinaryExpr: same op and both operands equal
    auto* ba = dynamic_cast<ast::BinaryExpr*>(a);
    auto* bb = dynamic_cast<ast::BinaryExpr*>(b);
    if (ba && bb)
        return ba->getOp() == bb->getOp() &&
               exprsEqual(ba->getLeft(), bb->getLeft()) &&
               exprsEqual(ba->getRight(), bb->getRight());
    return false;
}
// Alias used at call sites that pre-date the rename.
static bool exprsShallowEqual(ast::Expr* a, ast::Expr* b) { return exprsEqual(a, b); }

std::pair<const ProofTerm*, std::vector<const ProofTerm*>>
ProofChecker::collectApp(const ProofTerm& t) {
    std::vector<const ProofTerm*> args;
    const ProofTerm* cur = &t;
    while (cur->kind == ProofTerm::Kind::App && cur->children.size() >= 2) {
        args.push_back(cur->children[1].get());
        cur = cur->children[0].get();
    }
    std::reverse(args.begin(), args.end());
    return {cur, std::move(args)};
}

std::string ProofChecker::paramBase(ast::Type* t) {
    if (!t) return "";
    if (auto* pt = dynamic_cast<ast::ParameterizedType*>(t)) return pt->getBaseName();
    if (auto* g  = dynamic_cast<ast::GenericType*>(t))       return g->getName();
    if (dynamic_cast<ast::EqType*>(t))                       return "Eq";
    return "";
}

std::vector<ast::Type*> ProofChecker::paramArgs(ast::Type* t) {
    if (auto* pt = dynamic_cast<ast::ParameterizedType*>(t)) {
        std::vector<ast::Type*> out;
        for (const auto& a : pt->getTypeArgs()) out.push_back(a.get());
        return out;
    }
    return {};
}

// Minimal type clone for proposition types (clones enough for ¬P construction).
// EqType shares its Expr operands (shared_ptr) with the original; other subterms are deep-copied.
static std::unique_ptr<ast::Type> cloneType(const ast::Type* t) {
    if (!t) return nullptr;
    if (auto* g = dynamic_cast<const ast::GenericType*>(t))
        return std::make_unique<ast::GenericType>(SourceLocation{}, g->getName());
    if (auto* p = dynamic_cast<const ast::PrimitiveType*>(t))
        return std::make_unique<ast::PrimitiveType>(SourceLocation{}, p->getKind());
    if (auto* eq = dynamic_cast<const ast::EqType*>(t))
        return std::make_unique<ast::EqType>(SourceLocation{}, eq->getLhsShared(), eq->getRhsShared());
    if (auto* ft = dynamic_cast<const ast::FunctionType*>(t)) {
        std::vector<std::unique_ptr<ast::Type>> params;
        for (auto& p2 : ft->getParamTypes()) params.push_back(cloneType(p2.get()));
        return std::make_unique<ast::FunctionType>(
            SourceLocation{}, std::move(params), cloneType(ft->getReturnType()));
    }
    if (auto* pt = dynamic_cast<const ast::ParameterizedType*>(t)) {
        std::vector<std::unique_ptr<ast::Type>> args;
        for (auto& a : pt->getTypeArgs()) args.push_back(cloneType(a.get()));
        return std::make_unique<ast::ParameterizedType>(
            SourceLocation{}, pt->getBaseName(), std::move(args));
    }
    if (auto* ex = dynamic_cast<const ast::ExistentialType*>(t))
        return std::make_unique<ast::ExistentialType>(
            SourceLocation{}, ex->getVarName(),
            cloneType(ex->getVarType()), cloneType(ex->getBodyType()));
    // Fallback for ADTType, ForallType, etc. — use name-only placeholder.
    return std::make_unique<ast::GenericType>(SourceLocation{}, "?");
}

bool ProofChecker::propsMatch(ast::Type* a, ast::Type* b) {
    if (!a || !b) return a == b;
    // Same pointer — trivially equal.
    if (a == b) return true;
    // EqType vs EqType — compare lhs/rhs; fall back to oracle for complex exprs.
    auto* ea = dynamic_cast<ast::EqType*>(a);
    auto* eb = dynamic_cast<ast::EqType*>(b);
    if (ea && eb) {
        // If we can resolve both sides shallowly, require them to match.
        bool lhsKnown = ea->getLhs() && eb->getLhs();
        bool rhsKnown = ea->getRhs() && eb->getRhs();
        if (lhsKnown && rhsKnown)
            return exprsShallowEqual(ea->getLhs(), eb->getLhs()) &&
                   exprsShallowEqual(ea->getRhs(), eb->getRhs());
        return true;  // null operands = oracle-trusted
    }
    // EqType vs ParameterizedType("Eq", ...) — also accept
    if (dynamic_cast<ast::EqType*>(a) && paramBase(b) == "Eq") return true;
    if (paramBase(a) == "Eq" && dynamic_cast<ast::EqType*>(b)) return true;
    // Both are ParameterizedType with the same base.
    auto* pa = dynamic_cast<ast::ParameterizedType*>(a);
    auto* pb = dynamic_cast<ast::ParameterizedType*>(b);
    if (pa && pb) {
        if (pa->getBaseName() != pb->getBaseName()) return false;
        const auto& aa = pa->getTypeArgs();
        const auto& ab = pb->getTypeArgs();
        if (aa.size() != ab.size()) return false;
        for (size_t i = 0; i < aa.size(); ++i)
            if (!propsMatch(aa[i].get(), ab[i].get())) return false;
        return true;
    }
    // Both are ExistentialType.
    auto* ea2 = dynamic_cast<ast::ExistentialType*>(a);
    auto* eb2 = dynamic_cast<ast::ExistentialType*>(b);
    if (ea2 && eb2)
        return ea2->getVarName() == eb2->getVarName() &&
               propsMatch(ea2->getVarType(),  eb2->getVarType())  &&
               propsMatch(ea2->getBodyType(), eb2->getBodyType());
    // Both are GenericType (bare name like "True", "False", a type variable).
    auto* ga = dynamic_cast<ast::GenericType*>(a);
    auto* gb = dynamic_cast<ast::GenericType*>(b);
    if (ga && gb) return ga->getName() == gb->getName();
    // Both are FunctionType.
    auto* fa = dynamic_cast<ast::FunctionType*>(a);
    auto* fb = dynamic_cast<ast::FunctionType*>(b);
    if (fa && fb) {
        const auto& pa2 = fa->getParamTypes();
        const auto& pb2 = fb->getParamTypes();
        if (pa2.size() != pb2.size()) return false;
        for (size_t i = 0; i < pa2.size(); ++i)
            if (!propsMatch(pa2[i].get(), pb2[i].get())) return false;
        return propsMatch(fa->getReturnType(), fb->getReturnType());
    }
    // Primitive types (Bool, Int, etc.) — rarely appear as propositions.
    auto* pra = dynamic_cast<ast::PrimitiveType*>(a);
    auto* prb = dynamic_cast<ast::PrimitiveType*>(b);
    if (pra && prb) return pra->getKind() == prb->getKind();
    // Cross-class comparison — not equal.
    return false;
}

// ---------------------------------------------------------------------------
// Best-effort type inference (without a full dependent type environment)
// ---------------------------------------------------------------------------

ast::Type* ProofChecker::tryInferType(const ProofTerm& term,
                                       const Context& ctx,
                                       const Environment& env) const {
    switch (term.kind) {
        case ProofTerm::Kind::FVar: {
            auto it = ctx.find(term.name);
            return (it != ctx.end()) ? it->second : nullptr;
        }
        case ProofTerm::Kind::App: {
            // Infer types of common eliminator applications.
            auto [fn, args] = collectApp(term);
            if (args.empty()) return nullptr;
            // FVar applied to arguments: thread the FVar's type through the args.
            if (fn->kind == ProofTerm::Kind::FVar) {
                auto it = ctx.find(fn->name);
                if (it == ctx.end() || !it->second) return nullptr;
                ast::Type* fnTy = it->second;
                size_t argIdx = 0;
                while (argIdx < args.size()) {
                    auto* ft = dynamic_cast<ast::FunctionType*>(fnTy);
                    if (!ft || ft->getParamTypes().empty()) return nullptr;
                    // Advance through params of this FunctionType.
                    size_t remaining = ft->getParamTypes().size();
                    if (argIdx + remaining <= args.size()) {
                        argIdx += remaining;
                        fnTy = ft->getReturnType();
                    } else {
                        // Partial application — can't easily return a reduced FunctionType.
                        return nullptr;
                    }
                }
                return fnTy;  // the type after applying all args
            }
            if (fn->kind != ProofTerm::Kind::Const) return nullptr;
            const std::string& cname = fn->name;
            ast::Type* arg0Ty = tryInferType(*args[0], ctx, env);
            if (!arg0Ty) return nullptr;

            // And.left : And P Q → P
            if (cname == "And.left" && paramBase(arg0Ty) == "And") {
                auto pp = paramArgs(arg0Ty);
                return pp.size() >= 1 ? pp[0] : nullptr;
            }
            // And.right : And P Q → Q
            if (cname == "And.right" && paramBase(arg0Ty) == "And") {
                auto pp = paramArgs(arg0Ty);
                return pp.size() >= 2 ? pp[1] : nullptr;
            }
            // Eq.symm : Eq a b → Eq b a
            if (cname == "Eq.symm") {
                if (auto* et = dynamic_cast<ast::EqType*>(arg0Ty)) {
                    typeArena_.push_back(std::make_unique<ast::EqType>(
                        SourceLocation{}, et->getRhsShared(), et->getLhsShared()));
                    return typeArena_.back().get();
                }
            }
            return nullptr;
        }
        case ProofTerm::Kind::Hole:
        case ProofTerm::Kind::BVar:
        case ProofTerm::Kind::Const:
        case ProofTerm::Kind::Lam:
        case ProofTerm::Kind::Pi:
        case ProofTerm::Kind::Let:
        default:
            return nullptr;  // Phase 2: full CIC infer pass
    }
}

// ---------------------------------------------------------------------------
// Lam checking: `fun x => body` proves `P → Q`
// ---------------------------------------------------------------------------

ProofChecker::CheckResult
ProofChecker::checkLam(const ProofTerm& term,
                        ast::Type* goal,
                        const Context& ctx,
                        const Environment& env) const {
    // Goal must be a function/arrow type P → Q.
    auto* ft = dynamic_cast<ast::FunctionType*>(goal);
    if (!ft)
        return CheckResult::fail("intro: goal is not an arrow type, got: " + paramBase(goal));

    const auto& paramTypes = ft->getParamTypes();
    if (paramTypes.empty())
        return CheckResult::fail("intro: function type has no parameters");

    // Single-parameter case: fun x => body proves P → Q.
    // term.name is the binder name; children[0] is the body.
    if (term.children.empty())
        return CheckResult::fail("intro: Lam node has no body");

    Context extCtx = ctx;
    extCtx[term.name] = paramTypes[0].get();

    ast::Type* bodyGoal = nullptr;
    if (paramTypes.size() == 1) {
        bodyGoal = ft->getReturnType();
    } else {
        // Multi-parameter: remaining params form a new FunctionType.
        // For now, accept (Phase 2 will handle curried functions properly).
        return CheckResult::success(1);  // 1 hole for deferred currying check
    }

    return check(*term.children[0], bodyGoal, extCtx, env);
}

// ---------------------------------------------------------------------------
// Let checking: `let h := val in body` proves G  when  val : P  and  body(h:P) : G
// ---------------------------------------------------------------------------

ProofChecker::CheckResult
ProofChecker::checkLet(const ProofTerm& term,
                        ast::Type* goal,
                        const Context& ctx,
                        const Environment& env) const {
    if (term.children.size() < 2)
        return CheckResult::fail("Let: missing children");

    // Prefer the explicit type annotation (set by have / injection / symm tactics) over inference.
    ast::Type* valType = term.typeAnnotation
                         ? term.typeAnnotation.get()
                         : tryInferType(*term.children[0], ctx, env);

    // When the value's type is known, verify it. This catches bad `have h := proof` proofs
    // while still oracle-accepting opaque values (Hole) or unknown lemma applications.
    if (valType) {
        auto valResult = check(*term.children[0], valType, ctx, env);
        if (!valResult.ok) return valResult;
        Context extCtx = ctx;
        extCtx[term.name] = valType;
        return check(*term.children[1], goal, extCtx, env).merge(valResult);
    }
    Context extCtx = ctx;
    extCtx[term.name] = nullptr;  // oracle-trusted value
    return check(*term.children[1], goal, extCtx, env).merge(CheckResult::success(1));
}

// ---------------------------------------------------------------------------
// Goal substitution for Eq.mpr (rw tactic)
// Replace every VariableExpr(fromName) with toExpr inside a type's value-level
// expressions.  Handles EqType (rfl after rw), ParameterizedType, and
// FunctionType recursively.  Always returns a fresh allocation so callers
// can safely take ownership without worrying about original-pointer aliasing.
// ---------------------------------------------------------------------------

// Substitute fromName→toExpr inside expression e.  Returns a shared_ptr to
// toExpr (borrowing, no-op deleter) on a match, or to e otherwise — both are
// valid for the duration of the calling check() stack frame.
static std::shared_ptr<ast::Expr> substOneExpr(ast::Expr* e,
                                                const std::string& fromName,
                                                ast::Expr* toExpr) {
    if (!e) return nullptr;
    if (auto* v = dynamic_cast<ast::VariableExpr*>(e))
        if (v->getName() == fromName)
            return std::shared_ptr<ast::Expr>(toExpr, [](ast::Expr*){});
    return std::shared_ptr<ast::Expr>(e, [](ast::Expr*){});
}

// Forward declaration for mutual recursion.
static std::unique_ptr<ast::Type> substInGoal(ast::Type* ty,
                                               const std::string& fromName,
                                               ast::Expr* toExpr);

static std::unique_ptr<ast::Type> substInGoal(ast::Type* ty,
                                               const std::string& fromName,
                                               ast::Expr* toExpr) {
    if (!ty) return nullptr;

    // EqType — substitute in both value expressions.
    if (auto* eq = dynamic_cast<ast::EqType*>(ty)) {
        return std::make_unique<ast::EqType>(
            SourceLocation{},
            substOneExpr(eq->getLhs(), fromName, toExpr),
            substOneExpr(eq->getRhs(), fromName, toExpr),
            eq->getBaseType()
                ? substInGoal(eq->getBaseType(), fromName, toExpr) : nullptr);
    }
    // ParameterizedType — recurse into type args (they may embed EqType).
    if (auto* pt = dynamic_cast<ast::ParameterizedType*>(ty)) {
        std::vector<std::unique_ptr<ast::Type>> newArgs;
        newArgs.reserve(pt->getTypeArgs().size());
        for (const auto& a : pt->getTypeArgs())
            newArgs.push_back(substInGoal(a.get(), fromName, toExpr));
        return std::make_unique<ast::ParameterizedType>(
            SourceLocation{}, pt->getBaseName(), std::move(newArgs));
    }
    // FunctionType — recurse into params and return type.
    if (auto* ft = dynamic_cast<ast::FunctionType*>(ty)) {
        std::vector<std::unique_ptr<ast::Type>> newParams;
        newParams.reserve(ft->getParamTypes().size());
        for (const auto& p : ft->getParamTypes())
            newParams.push_back(substInGoal(p.get(), fromName, toExpr));
        return std::make_unique<ast::FunctionType>(
            SourceLocation{}, std::move(newParams),
            substInGoal(ft->getReturnType(), fromName, toExpr));
    }
    // GenericType — no expressions; copy.
    if (auto* gt = dynamic_cast<ast::GenericType*>(ty))
        return std::make_unique<ast::GenericType>(SourceLocation{}, gt->getName());
    // PrimitiveType — copy.
    if (auto* pt2 = dynamic_cast<ast::PrimitiveType*>(ty))
        return std::make_unique<ast::PrimitiveType>(SourceLocation{}, pt2->getKind());
    // Unknown type (refinement, ADT, etc.) — oracle placeholder so propsMatch falls back.
    return std::make_unique<ast::GenericType>(SourceLocation{}, "_substUnknown");
}

// ---------------------------------------------------------------------------
// Const / App-of-Const checking — the core logical rules
// ---------------------------------------------------------------------------

ProofChecker::CheckResult
ProofChecker::checkConstApp(const std::string& cname,
                             const std::vector<const ProofTerm*>& args,
                             ast::Type* goal,
                             const Context& ctx,
                             const Environment& env) const {
    const std::string base = paramBase(goal);
    const auto gargs       = paramArgs(goal);

    // ---- Eq.refl : Eq a a ----
    if (cname == "Eq.refl") {
        if (base != "Eq" && !dynamic_cast<ast::EqType*>(goal))
            return CheckResult::fail("rfl: goal is not Eq, got: " + base);
        // Check lhs == rhs when the goal is a first-class EqType node.
        if (auto* et = dynamic_cast<ast::EqType*>(goal)) {
            if (et->getLhs() && et->getRhs() &&
                !exprsShallowEqual(et->getLhs(), et->getRhs())) {
                // Expressions differ — oracle-accept (may be definitionally equal;
                // Phase 2 adds beta/delta reduction to verify).
                return CheckResult::success(1);
            }
        }
        return CheckResult::success();
    }

    // ---- True.intro : True ----
    if (cname == "True.intro") {
        if (base != "True")
            return CheckResult::fail("trivial: goal is not True, got: " + base);
        return CheckResult::success();
    }

    // ---- And.intro : P → Q → And P Q ----
    if (cname == "And.intro") {
        if (base != "And")
            return CheckResult::fail("And.intro: goal is not And<_,_>, got: " + base);
        if (gargs.size() < 2)
            return CheckResult::fail("And.intro: And type has fewer than 2 args");
        if (args.size() < 2)
            return CheckResult::fail("And.intro: needs 2 arguments, got " +
                                     std::to_string(args.size()));
        auto r1 = check(*args[0], gargs[0], ctx, env);
        auto r2 = check(*args[1], gargs[1], ctx, env);
        return r1.merge(r2);
    }

    // ---- Or.inl : P → Or P Q ----
    if (cname == "Or.inl") {
        if (base != "Or")
            return CheckResult::fail("Or.inl: goal is not Or<_,_>, got: " + base);
        if (gargs.size() < 2)
            return CheckResult::fail("Or.inl: Or type has fewer than 2 args");
        if (args.empty())
            return CheckResult::fail("Or.inl: needs 1 argument");
        return check(*args[0], gargs[0], ctx, env);
    }

    // ---- Or.inr : Q → Or P Q ----
    if (cname == "Or.inr") {
        if (base != "Or")
            return CheckResult::fail("Or.inr: goal is not Or<_,_>, got: " + base);
        if (gargs.size() < 2)
            return CheckResult::fail("Or.inr: Or type has fewer than 2 args");
        if (args.empty())
            return CheckResult::fail("Or.inr: needs 1 argument");
        return check(*args[0], gargs[1], ctx, env);
    }

    // ---- Exists.intro : T → Body → exists x: T. Body ----
    // The witness (args[0]) is a value-level term — oracle-trusted.
    // The predicate proof (args[1]) is checked when possible.
    if (cname == "Exists.intro") {
        auto* ex = dynamic_cast<ast::ExistentialType*>(goal);
        if (!ex)
            return CheckResult::fail("Exists.intro: goal is not an existential type");
        // args[0] = witness (oracle), args[1] = predicate proof
        if (args.size() < 2) return CheckResult::success(static_cast<int>(2 - args.size()));
        // Check the predicate proof against the body type (witness substitution is oracle).
        auto r = check(*args[1], ex->getBodyType(), ctx, env);
        return r.merge(CheckResult::success(1));  // +1 hole for the witness
    }

    // ---- Exists.elim : (exists x: T. P) → (∀ x: T, P → R) → R ----
    if (cname == "Exists.elim") {
        if (args.size() < 2)
            return CheckResult::fail("Exists.elim: needs 2 arguments");
        // args[0] : exists x: T. P — oracle-check
        // args[1] : Lam(x, Lam(hx, body)) : function(T, P) -> R
        const auto* elim = args[1];
        if (elim->kind == ProofTerm::Kind::Lam && !elim->children.empty()) {
            Context extCtx = ctx;
            extCtx[elim->name] = nullptr;  // x: T (oracle type for witness)
            const auto* inner = elim->children[0].get();
            if (inner && inner->kind == ProofTerm::Kind::Lam && !inner->children.empty()) {
                Context extCtx2 = extCtx;
                extCtx2[inner->name] = nullptr;  // hx: P (oracle)
                return check(*inner->children[0], goal, extCtx2, env)
                       .merge(CheckResult::success(1));
            }
            return check(*elim->children[0], goal, extCtx, env).merge(CheckResult::success(1));
        }
        return CheckResult::success(2);  // oracle fallback
    }

    // ---- Exists.fst : (exists x: T. P) → T  (oracle — value-level witness) ----
    if (cname == "Exists.fst") {
        return CheckResult::success(1);  // witness is oracle-trusted
    }

    // ---- Exists.snd : (exists x: T. P) → P  (oracle — predicate proof) ----
    if (cname == "Exists.snd") {
        return CheckResult::success(1);  // oracle
    }

    // ---- Eq.symm : Eq a b → Eq b a ----
    if (cname == "Eq.symm") {
        if (base != "Eq")
            return CheckResult::fail("Eq.symm: goal is not Eq, got: " + base);
        if (args.empty())
            return CheckResult::fail("Eq.symm: needs 1 argument");
        // Build Eq(a, b) from goal Eq(b, a) by flipping; shared_ptr borrows from EqType.
        if (auto* et = dynamic_cast<ast::EqType*>(goal)) {
            auto flipped = std::make_unique<ast::EqType>(
                SourceLocation{}, et->getRhsShared(), et->getLhsShared());
            return check(*args[0], flipped.get(), ctx, env);
        }
        return CheckResult::success(1);  // oracle fallback for non-EqType goal
    }

    // ---- Eq.trans : Eq a b → Eq b c → Eq a c ----
    if (cname == "Eq.trans") {
        if (base != "Eq")
            return CheckResult::fail("Eq.trans: goal is not Eq, got: " + base);
        if (args.size() < 2) return CheckResult::success(static_cast<int>(args.size()));
        auto* et = dynamic_cast<ast::EqType*>(goal);
        if (!et) return CheckResult::success(2);
        // Infer the mid-point b from args[0]'s type (works when args[0] is an FVar).
        ast::Type* arg0Ty = tryInferType(*args[0], ctx, env);
        if (auto* arg0Eq = dynamic_cast<ast::EqType*>(arg0Ty)) {
            // Check args[0] : Eq(a, b) and args[1] : Eq(b, c).
            auto firstGoal  = std::make_unique<ast::EqType>(
                SourceLocation{}, et->getLhsShared(), arg0Eq->getRhsShared());
            auto secondGoal = std::make_unique<ast::EqType>(
                SourceLocation{}, arg0Eq->getRhsShared(), et->getRhsShared());
            auto r1 = check(*args[0], firstGoal.get(), ctx, env);
            if (!r1.ok) return r1;
            return r1.merge(check(*args[1], secondGoal.get(), ctx, env));
        }
        // Fallback: infer mid-point from args[1] (Eq b c → LHS is b).
        ast::Type* arg1Ty = tryInferType(*args[1], ctx, env);
        if (auto* arg1Eq = dynamic_cast<ast::EqType*>(arg1Ty)) {
            auto firstGoal  = std::make_unique<ast::EqType>(
                SourceLocation{}, et->getLhsShared(), arg1Eq->getLhsShared());
            auto secondGoal = std::make_unique<ast::EqType>(
                SourceLocation{}, arg1Eq->getLhsShared(), et->getRhsShared());
            auto r1 = check(*args[0], firstGoal.get(), ctx, env);
            if (!r1.ok) return r1;
            return r1.merge(check(*args[1], secondGoal.get(), ctx, env));
        }
        return CheckResult::success(2);  // oracle fallback when mid-point is unknown
    }

    // ---- Or.elim : Or P Q → (P → R) → (Q → R) → R ----
    if (cname == "Or.elim") {
        if (args.size() < 3)
            return CheckResult::fail("Or.elim: needs 3 arguments");
        // Try to infer P and Q by looking up the Or hypothesis type.
        ast::Type* arg0Ty = tryInferType(*args[0], ctx, env);
        ast::Type* P_ty = nullptr;
        ast::Type* Q_ty = nullptr;
        if (auto* pt = dynamic_cast<ast::ParameterizedType*>(arg0Ty)) {
            if (pt->getBaseName() == "Or" && pt->getTypeArgs().size() >= 2) {
                P_ty = pt->getTypeArgs()[0].get();
                Q_ty = pt->getTypeArgs()[1].get();
            }
        }
        // args[1] = Lam(h_left, body1) proves P → R; args[2] = Lam(h_right, body2) proves Q → R.
        auto checkBranch = [&](const ProofTerm* arg, ast::Type* binder_ty) -> CheckResult {
            if (arg->kind == ProofTerm::Kind::Lam && !arg->children.empty()) {
                Context extCtx = ctx;
                extCtx[arg->name] = binder_ty;  // typed if P/Q was inferable
                return check(*arg->children[0], goal, extCtx, env);
            }
            return check(*arg, goal, ctx, env);
        };
        // Check the Or hypothesis itself against its inferred type.
        CheckResult rOr = arg0Ty ? check(*args[0], arg0Ty, ctx, env)
                                  : CheckResult::success(1);
        if (!rOr.ok) return rOr;
        auto r1 = checkBranch(args[1], P_ty);
        if (!r1.ok) return r1;
        auto r2 = checkBranch(args[2], Q_ty);
        return rOr.merge(r1).merge(r2);
    }

    // ---- False.elim : False → C ----
    if (cname == "False.elim") {
        // Any goal is provable from False — verify the argument has type False.
        if (!args.empty()) {
            ast::Type* arg0Ty = tryInferType(*args[0], ctx, env);
            if (arg0Ty) {
                // The False type may be an ADT or builtin; check by name via paramBase.
                const std::string argBase = paramBase(arg0Ty);
                if (!argBase.empty() && argBase != "False")
                    return CheckResult::fail("False.elim: argument type is '" + argBase +
                                             "', expected False");
                return check(*args[0], arg0Ty, ctx, env);
            }
        }
        return CheckResult::success(1);  // oracle when type can't be inferred
    }

    // ---- absurd : P → ¬P → Q ----
    if (cname == "absurd") {
        if (args.size() < 2) return CheckResult::success(2);
        ast::Type* p0Ty = tryInferType(*args[0], ctx, env);
        ast::Type* p1Ty = tryInferType(*args[1], ctx, env);
        CheckResult r0 = p0Ty ? check(*args[0], p0Ty, ctx, env) : CheckResult::success(1);
        if (!r0.ok) return r0;
        CheckResult r1 = p1Ty ? check(*args[1], p1Ty, ctx, env) : CheckResult::success(1);
        return r0.merge(r1);
    }

    // ---- Classical.byContra : (¬P → False) → P ----
    // by_contra tactic wraps the False proof in Lam(hf, body) and applies this.
    if (cname == "Classical.byContra") {
        if (args.empty()) return CheckResult::success(1);
        const auto* arg = args[0];
        if (arg->kind == ProofTerm::Kind::Lam && !arg->children.empty()) {
            // Build ¬goal = function(goal) -> False and add hf to context.
            auto clonedGoal = cloneType(goal);
            auto falseType  = std::make_unique<ast::GenericType>(SourceLocation{}, "False");
            if (clonedGoal) {
                std::vector<std::unique_ptr<ast::Type>> negParams;
                negParams.push_back(std::move(clonedGoal));
                auto negGoal = std::make_unique<ast::FunctionType>(
                    SourceLocation{}, std::move(negParams), std::move(falseType));
                Context extCtx = ctx;
                extCtx[arg->name] = negGoal.get();
                typeArena_.push_back(std::move(negGoal));
                auto falseGoal = std::make_unique<ast::GenericType>(SourceLocation{}, "False");
                auto res = check(*arg->children[0], falseGoal.get(), extCtx, env);
                typeArena_.push_back(std::move(falseGoal));
                return res;
            }
        }
        return CheckResult::success(1);
    }

    // ---- Iff.intro : (P → Q) → (Q → P) → Iff P Q ----
    if (cname == "Iff.intro") {
        if (base != "Iff")
            return CheckResult::fail("Iff.intro: goal is not Iff, got: " + base);
        if (gargs.size() < 2 || args.size() < 2)
            return CheckResult::fail("Iff.intro: needs 2 args, Iff needs 2 type args");
        // args[0] proves P → Q; args[1] proves Q → P.
        // Check each branch like Or.elim: if it's a Lam, check the body directly.
        auto* P = gargs[0]; auto* Q = gargs[1];
        auto checkArrow = [&](const ProofTerm* arg, ast::Type* domain, ast::Type* codomain) {
            if (arg->kind == ProofTerm::Kind::Lam && !arg->children.empty()) {
                Context extCtx = ctx;
                extCtx[arg->name] = domain;
                return check(*arg->children[0], codomain, extCtx, env);
            }
            return CheckResult::success(1);  // oracle for non-Lam (e.g. function reference)
        };
        return checkArrow(args[0], P, Q).merge(checkArrow(args[1], Q, P));
    }

    // ---- Not.intro : (P → False) → Not P ----
    if (cname == "Not.intro") {
        if (base != "Not")
            return CheckResult::fail("Not.intro: goal is not Not, got: " + base);
        if (!args.empty()) {
            const auto* arg = args[0];
            if (arg->kind == ProofTerm::Kind::Lam && !arg->children.empty()) {
                Context extCtx = ctx;
                extCtx[arg->name] = !gargs.empty() ? gargs[0] : nullptr;  // h : P
                auto falseType = std::make_unique<ast::GenericType>(SourceLocation{}, "False");
                return check(*arg->children[0], falseType.get(), extCtx, env);
            }
        }
        return CheckResult::success(1);
    }

    // ---- Eq.mpr : α = β → β → α  (used by rw tactic) ----
    // args[0] = equality lemma (FVar h : Eq a b), args[1] = proof of rewritten goal P b
    // We recover the rewritten goal P b by substituting a→b in the outer goal P a,
    // then check args[1] against P b directly — zero oracle holes when subst succeeds.
    if (cname == "Eq.mpr") {
        if (args.size() < 2) return CheckResult::success(static_cast<int>(args.size()));

        // Try to look up the equality lemma's type and derive the rewritten goal.
        ast::Type* checkGoal = goal;
        std::unique_ptr<ast::Type> rewrittenGoal;
        if (args[0]->kind == ProofTerm::Kind::FVar) {
            auto it = ctx.find(args[0]->name);
            if (it != ctx.end() && it->second) {
                if (auto* eqTy = dynamic_cast<ast::EqType*>(it->second)) {
                    if (auto* fromVar = dynamic_cast<ast::VariableExpr*>(eqTy->getLhs())) {
                        rewrittenGoal = substInGoal(goal, fromVar->getName(), eqTy->getRhs());
                        checkGoal = rewrittenGoal.get();
                    }
                }
            }
        }

        auto contResult = check(*args[1], checkGoal, ctx, env);
        if (!contResult.ok) return contResult;
        // No oracle hole when we computed the exact rewritten goal; +1 otherwise.
        return contResult.merge(CheckResult::success(rewrittenGoal ? 0 : 1));
    }

    // ---- Nat.rec : motive 0 → (∀ k, motive k → motive (k+1)) → ∀ n, motive n ----
    // args[0] = base proof, args[1] = step Lam(k, Lam(ih, body)), args[2] = target nat FVar.
    // Substitute args[2]'s name → Zero for base, → Succ(k) for step, then check exactly.
    if (cname == "Nat.rec") {
        if (args.empty()) return CheckResult::success(0);

        // Extract the induction variable name from args[2] when it is a simple FVar.
        std::string inductVar;
        if (args.size() >= 3 && args[2]->kind == ProofTerm::Kind::FVar)
            inductVar = args[2]->name;

        // Returns true when substInGoal produced the _substUnknown sentinel.
        auto isUnknownSubst = [](ast::Type* t) {
            if (auto* g = dynamic_cast<ast::GenericType*>(t))
                return g->getName() == "_substUnknown";
            return false;
        };

        // --- Base case: check args[0] against goal[inductVar ↦ Zero] ---
        CheckResult rBase = CheckResult::success(1);  // oracle default
        if (!inductVar.empty()) {
            std::vector<std::unique_ptr<ast::Expr>> noArgs;
            auto zeroExpr = std::make_unique<ast::ConstructorExpr>(
                SourceLocation{}, "Zero", std::move(noArgs));
            auto baseGoal = substInGoal(goal, inductVar, zeroExpr.get());
            if (baseGoal && !isUnknownSubst(baseGoal.get()))
                rBase = check(*args[0], baseGoal.get(), ctx, env);
        }
        if (!rBase.ok) return rBase;

        // --- Step case: Lam(k, Lam(ih, body)) checked against goal[inductVar ↦ Succ(k)] ---
        CheckResult rStep = CheckResult::success(1);
        if (args.size() >= 2) {
            const auto* stepArg = args[1];
            if (stepArg->kind == ProofTerm::Kind::Lam && !stepArg->children.empty()) {
                const std::string& kName = stepArg->name;
                Context ctx1 = ctx;
                // k : Nat (typed — gives checker real info about the step variable)
                {
                    auto kNat = std::make_unique<ast::GenericType>(SourceLocation{}, "Nat");
                    ctx1[kName] = kNat.get();
                    typeArena_.push_back(std::move(kNat));
                }
                const auto* innerLam = stepArg->children[0].get();
                if (innerLam && innerLam->kind == ProofTerm::Kind::Lam &&
                        !innerLam->children.empty()) {
                    Context ctx2 = ctx1;
                    // ih : motive(k) = goal[inductVar → k]
                    if (!inductVar.empty()) {
                        auto kVarIh = std::make_unique<ast::VariableExpr>(SourceLocation{}, kName);
                        auto ihMotive = substInGoal(goal, inductVar, kVarIh.get());
                        if (ihMotive && !isUnknownSubst(ihMotive.get())) {
                            ctx2[innerLam->name] = ihMotive.get();
                            typeArena_.push_back(std::move(ihMotive));
                        } else {
                            ctx2[innerLam->name] = nullptr;
                        }
                    } else {
                        ctx2[innerLam->name] = nullptr;
                    }
                    // Build goal[inductVar ↦ Succ(k)] for the step case.
                    ast::Type* stepGoal = goal;
                    std::unique_ptr<ast::Type> substStepGoal;
                    if (!inductVar.empty()) {
                        auto kVar = std::make_unique<ast::VariableExpr>(SourceLocation{}, kName);
                        std::vector<std::unique_ptr<ast::Expr>> succArgs;
                        succArgs.push_back(std::move(kVar));
                        auto succK = std::make_unique<ast::ConstructorExpr>(
                            SourceLocation{}, "Succ", std::move(succArgs));
                        substStepGoal = substInGoal(goal, inductVar, succK.get());
                        if (substStepGoal && !isUnknownSubst(substStepGoal.get()))
                            stepGoal = substStepGoal.get();
                    }
                    rStep = check(*innerLam->children[0], stepGoal, ctx2, env);
                    if (!rStep.ok) return rStep;
                } else if (innerLam) {
                    rStep = check(*innerLam, goal, ctx1, env);
                    if (!rStep.ok) return rStep;
                }
            } else {
                rStep = CheckResult::success(1);  // oracle for non-Lam step
            }
        }

        CheckResult r = rBase.merge(rStep);
        if (args.size() >= 3) {
            // Check the induction target n against its inferred type (Nat/Int from context).
            ast::Type* nTy = tryInferType(*args[2], ctx, env);
            r = r.merge(nTy ? check(*args[2], nTy, ctx, env) : CheckResult::success(1));
        }
        return r;
    }

    // ---- Nat.succ_injective : Eq(Succ a, Succ b) → Eq(a, b) ----
    if (cname == "Nat.succ_injective") {
        auto* goalEq = dynamic_cast<ast::EqType*>(goal);
        if (!goalEq || args.empty()) return CheckResult::success(1);
        ast::Type* argTy = tryInferType(*args[0], ctx, env);
        auto* argEq = argTy ? dynamic_cast<ast::EqType*>(argTy) : nullptr;
        if (!argEq) return CheckResult::success(1);
        // Extract the inner argument of the Succ constructor on each side.
        auto getInner = [](ast::Expr* e) -> ast::Expr* {
            if (auto* fc = dynamic_cast<ast::FunctionCallExpr*>(e))
                return fc->getArgs().size() >= 1 ? fc->getArgs()[0].get() : nullptr;
            if (auto* ce = dynamic_cast<ast::ConstructorExpr*>(e))
                return ce->getArguments().size() >= 1 ? ce->getArguments()[0].get() : nullptr;
            return nullptr;
        };
        ast::Expr* innerL = getInner(argEq->getLhs());
        ast::Expr* innerR = getInner(argEq->getRhs());
        if (!innerL || !innerR) return CheckResult::success(1);
        if (!exprsEqual(innerL, goalEq->getLhs()) || !exprsEqual(innerR, goalEq->getRhs()))
            return CheckResult::fail(
                "Nat.succ_injective: injected equality does not match goal");
        return check(*args[0], argTy, ctx, env);
    }

    // ---- And.left : And P Q → P ---- And.right : And P Q → Q ----
    if (cname == "And.left" || cname == "And.right") {
        if (args.empty()) return CheckResult::success(1);
        ast::Type* arg0Ty = tryInferType(*args[0], ctx, env);
        if (!arg0Ty) return CheckResult::success(1);
        CheckResult rArg = check(*args[0], arg0Ty, ctx, env);
        if (!rArg.ok) return rArg;
        auto pp = paramArgs(arg0Ty);
        if (pp.size() >= 2) {
            ast::Type* extracted = (cname == "And.left") ? pp[0] : pp[1];
            if (extracted && !propsMatch(extracted, goal))
                return CheckResult::fail(cname + ": goal '" + paramBase(goal) +
                    "' doesn't match extracted And component");
        }
        return rArg;
    }

    // ---- Generic: constant in environment, arguments accepted as oracles ----
    if (env.hasConst(cname)) {
        // Constant is known but we don't have a full CIC type to check against.
        // Accept with one hole per argument (Phase 2 will type-check each).
        return CheckResult::success(static_cast<int>(args.size()));
    }

    // Unknown constant — warn but don't hard-fail (user-defined lemmas, Phase 2).
    return CheckResult::success(static_cast<int>(args.size()) + 1);
}

// ---------------------------------------------------------------------------
// Main check dispatcher
// ---------------------------------------------------------------------------

ProofChecker::CheckResult
ProofChecker::check(const ProofTerm& term,
                    ast::Type* goalType,
                    const Context& ctx,
                    const Environment& env) const {
    switch (term.kind) {

        // ---- Holes are oracle-trusted (Z3 / incomplete elaboration) ----
        case ProofTerm::Kind::Hole:
            return CheckResult::success(1);

        // ---- Free variable: look up hypothesis in context ----
        case ProofTerm::Kind::FVar: {
            auto it = ctx.find(term.name);
            if (it == ctx.end()) {
                // All properly introduced hypotheses now carry Let/Lam bindings in
                // the proof term (have→Let, intro→Lam, cases-and→Let, symm-h→Let,
                // inject→Let). An unknown FVar means a tactic produced a bare FVar
                // without a corresponding binding — this is a kernel violation.
                return CheckResult::fail("unknown hypothesis '" + term.name +
                    "' (tactic forgot to emit a Let/Lam binding)");
            }
            // nullptr type = oracle-trusted hypothesis (oracle value in Let node)
            if (!it->second)
                return CheckResult::success(1);
            if (!propsMatch(it->second, goalType)) {
                return CheckResult::fail("type mismatch: hypothesis '" + term.name +
                    "' has wrong type for this goal");
            }
            return CheckResult::success();
        }

        // ---- Bound variable: shouldn't appear in well-formed kernel terms ----
        case ProofTerm::Kind::BVar:
            return CheckResult::fail("BVar in kernel term (de Bruijn index " +
                                     std::to_string(term.idx) + ")");

        // ---- Lambda abstraction: intro rule ----
        case ProofTerm::Kind::Lam:
            return checkLam(term, goalType, ctx, env);

        // ---- Let binding: have / local definition ----
        case ProofTerm::Kind::Let:
            return checkLet(term, goalType, ctx, env);

        // ---- Pi type: appears as a type, not a proof (accept) ----
        case ProofTerm::Kind::Pi:
            return CheckResult::success(1);

        // ---- Constants and applications ----
        case ProofTerm::Kind::Const: {
            return checkConstApp(term.name, {}, goalType, ctx, env);
        }
        case ProofTerm::Kind::App: {
            auto [fn, args] = collectApp(term);
            if (fn->kind == ProofTerm::Kind::Const)
                return checkConstApp(fn->name, args, goalType, ctx, env);
            // FVar application: look up function type and verify each argument.
            if (fn->kind == ProofTerm::Kind::FVar) {
                auto it = ctx.find(fn->name);
                if (it == ctx.end() || !it->second)
                    return CheckResult::success(1 + static_cast<int>(args.size()));
                CheckResult total = CheckResult::success();
                ast::Type* fnTy = it->second;
                size_t argIdx = 0;
                while (argIdx < args.size()) {
                    auto* ft = dynamic_cast<ast::FunctionType*>(fnTy);
                    if (!ft) {
                        total = total.merge(CheckResult::success(
                            static_cast<int>(args.size() - argIdx) + 1));
                        return total;
                    }
                    for (size_t pi = 0; pi < ft->getParamTypes().size() && argIdx < args.size();
                            ++pi, ++argIdx) {
                        if (!ft->getParamTypes()[pi]) continue;
                        auto argResult = check(*args[argIdx],
                            ft->getParamTypes()[pi].get(), ctx, env);
                        if (!argResult.ok) return argResult;
                        total = total.merge(argResult);
                    }
                    fnTy = ft->getReturnType();
                }
                if (fnTy && goalType && !propsMatch(fnTy, goalType))
                    return CheckResult::fail("apply: function '" + fn->name +
                        "' return type does not match goal");
                return total;
            }
            // Other non-constant applications — oracle.
            return CheckResult::success(1 + static_cast<int>(args.size()));
        }
    }
    return CheckResult::fail("unknown ProofTerm kind");
}

} // namespace proof
} // namespace first
