#include "first/macro/macro_expander.h"
#include "first/ast/declarations.h"
#include "first/ast/expressions.h"
#include "first/ast/statements.h"
#include "first/ast/patterns.h"
#include "first/ast/match_case.h"
#include "first/error_reporter.h"
#include <stdexcept>
#include <sstream>
#include <cassert>

namespace first {
namespace macro {

// ─────────────────────────────────────────────────────────────────────────────
// Helpers
// ─────────────────────────────────────────────────────────────────────────────

static std::string opToStr(ast::BinaryExpr::Op op) {
    switch (op) {
    case ast::BinaryExpr::Op::Add: return "+";
    case ast::BinaryExpr::Op::Sub: return "-";
    case ast::BinaryExpr::Op::Mul: return "*";
    case ast::BinaryExpr::Op::Div: return "/";
    case ast::BinaryExpr::Op::Mod: return "%";
    case ast::BinaryExpr::Op::Eq:  return "==";
    case ast::BinaryExpr::Op::Ne:  return "!=";
    case ast::BinaryExpr::Op::Lt:  return "<";
    case ast::BinaryExpr::Op::Le:  return "<=";
    case ast::BinaryExpr::Op::Gt:  return ">";
    case ast::BinaryExpr::Op::Ge:  return ">=";
    case ast::BinaryExpr::Op::And: return "&&";
    case ast::BinaryExpr::Op::Or:  return "||";
    }
    return "?";
}

static ast::BinaryExpr::Op strToOp(const std::string& s) {
    if (s == "+")  return ast::BinaryExpr::Op::Add;
    if (s == "-")  return ast::BinaryExpr::Op::Sub;
    if (s == "*")  return ast::BinaryExpr::Op::Mul;
    if (s == "/")  return ast::BinaryExpr::Op::Div;
    if (s == "%")  return ast::BinaryExpr::Op::Mod;
    if (s == "==") return ast::BinaryExpr::Op::Eq;
    if (s == "!=") return ast::BinaryExpr::Op::Ne;
    if (s == "<")  return ast::BinaryExpr::Op::Lt;
    if (s == "<=") return ast::BinaryExpr::Op::Le;
    if (s == ">")  return ast::BinaryExpr::Op::Gt;
    if (s == ">=") return ast::BinaryExpr::Op::Ge;
    if (s == "&&") return ast::BinaryExpr::Op::And;
    if (s == "||") return ast::BinaryExpr::Op::Or;
    return ast::BinaryExpr::Op::Add;
}

// ─────────────────────────────────────────────────────────────────────────────
// Construction
// ─────────────────────────────────────────────────────────────────────────────

MacroExpander::MacroExpander(first::ErrorReporter& reporter)
    : reporter_(reporter) {}

void MacroExpander::error(const SourceLocation& loc, const std::string& msg) {
    reporter_.error(loc, "Macro error: " + msg);
}

std::string MacroExpander::gensym(const std::string& base) {
    return base + "_m" + std::to_string(++gensymCounter_);
}

// ─────────────────────────────────────────────────────────────────────────────
// expand() — entry point
// ─────────────────────────────────────────────────────────────────────────────

void MacroExpander::expand(ast::Program* program) {
    if (!program) return;

    // Collect exported macros from imported modules first (lower priority than local).
    if (moduleResolver_) {
        for (const auto& modName : moduleResolver_->getLoadedModuleNames()) {
            ast::Program* modProg = moduleResolver_->getModule(modName);
            if (!modProg) continue;
            for (const auto& md : modProg->getMacros()) {
                if (md && md->isExported())
                    macros_.emplace(md->getName(), md.get()); // don't overwrite local
            }
        }
    }

    // Collect macros from the current program (overrides any same-named imported macro).
    for (const auto& md : program->getMacros()) {
        if (md) macros_[md->getName()] = md.get();
    }

    if (macros_.empty()) return; // nothing to do

    // Expand all function and interaction bodies.
    for (const auto& fn : program->getFunctions()) {
        if (fn) expandFunction(fn.get());
    }
    for (const auto& ia : program->getInteractions()) {
        if (ia) expandInteraction(ia.get());
    }
}

// ─────────────────────────────────────────────────────────────────────────────
// AST rewriter
// ─────────────────────────────────────────────────────────────────────────────

void MacroExpander::expandFunction(ast::FunctionDecl* fn) {
    if (!fn) return;
    auto& body = const_cast<std::vector<std::unique_ptr<ast::Stmt>>&>(fn->getBody());
    for (auto& stmt : body) {
        if (stmt) {
            auto expanded = expandStmt(stmt.get());
            if (expanded) stmt = std::move(expanded);
        }
    }
}

void MacroExpander::expandInteraction(ast::InteractionDecl* ia) {
    if (!ia) return;
    auto& body = const_cast<std::vector<std::unique_ptr<ast::Stmt>>&>(ia->getBody());
    for (auto& stmt : body) {
        if (stmt) {
            auto expanded = expandStmt(stmt.get());
            if (expanded) stmt = std::move(expanded);
        }
    }
}

std::unique_ptr<ast::Stmt> MacroExpander::expandStmt(ast::Stmt* stmt) {
    if (!stmt) return nullptr;
    if (auto* ret = dynamic_cast<ast::ReturnStmt*>(stmt)) {
        if (ret->getValue()) {
            auto expanded = expandExpr(ret->getValue());
            if (expanded) {
                return std::make_unique<ast::ReturnStmt>(
                    ret->getLocation(), std::move(expanded));
            }
        }
        return nullptr;
    }
    if (auto* vd = dynamic_cast<ast::VariableDecl*>(stmt)) {
        if (vd->getInitializer()) {
            auto expanded = expandExpr(vd->getInitializer());
            if (expanded) {
                return std::make_unique<ast::VariableDecl>(
                    vd->getLocation(), vd->getName(),
                    vd->getMutability(),
                    nullptr, // type annotation — not cloning for simplicity
                    std::move(expanded));
            }
        }
        return nullptr;
    }
    if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt)) {
        if (es->getExpr()) {
            auto expanded = expandExpr(es->getExpr());
            if (expanded) {
                return std::make_unique<ast::ExprStmt>(
                    es->getLocation(), std::move(expanded));
            }
        }
        return nullptr;
    }
    return nullptr;
}

std::unique_ptr<ast::Expr> MacroExpander::expandExpr(ast::Expr* expr) {
    if (!expr) return nullptr;

    // FunctionCallExpr: check if callee is a macro name
    if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(expr)) {
        const std::string& name = call->getName();
        if (macros_.count(name)) {
            auto expanded = expandMacroCall(name, call->getArgs(), call->getLocation());
            if (expanded) return expanded;
        }
        // Otherwise expand arguments recursively
        std::vector<std::unique_ptr<ast::Expr>> newArgs;
        bool changed = false;
        for (const auto& arg : call->getArgs()) {
            auto ea = expandExpr(arg.get());
            if (ea) { newArgs.push_back(std::move(ea)); changed = true; }
            else    { newArgs.push_back(nullptr); }
        }
        if (changed) {
            return std::make_unique<ast::FunctionCallExpr>(
                call->getLocation(), name, std::move(newArgs));
        }
        return nullptr;
    }

    // BinaryExpr: expand both sides
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        auto l = expandExpr(bin->getLeft());
        auto r = expandExpr(bin->getRight());
        if (l || r) {
            // We need to clone unexpanded side — for now just return nullptr (no change)
            // For simplicity: only expand if at least one side changed.
            // A full clone would require deep copy; skip for MVP.
        }
        return nullptr;
    }

    // IfExpr: expand condition and branches
    if (auto* ie = dynamic_cast<ast::IfExpr*>(expr)) {
        auto cond   = expandExpr(ie->getCondition());
        auto thenB  = expandExpr(ie->getThenBranch());
        auto elseB  = ie->getElseBranch() ? expandExpr(ie->getElseBranch()) : nullptr;
        (void)cond; (void)thenB; (void)elseB;
        return nullptr; // no macro call at top level here
    }

    return nullptr; // no change
}

std::unique_ptr<ast::Expr> MacroExpander::expandMacroCall(
        const std::string& macroName,
        const std::vector<std::unique_ptr<ast::Expr>>& args,
        const SourceLocation& loc) {

    ast::MacroDecl* md = macros_[macroName];
    const auto& params = md->getParams();

    if (args.size() != params.size()) {
        error(loc, "macro '" + macroName + "' expects " +
              std::to_string(params.size()) + " argument(s), got " +
              std::to_string(args.size()));
        return nullptr;
    }

    if (evalDepth_ >= kMaxDepth) {
        error(loc, "macro expansion depth limit reached (possible infinite recursion)");
        return nullptr;
    }
    ++evalDepth_;

    // Build the eval environment: map each param name → Syntax value of arg
    Env env;
    for (size_t i = 0; i < params.size(); ++i) {
        if (!args[i]) continue;
        InterpreterVal sv = exprToSyntax(args[i].get(), env);
        env[params[i]] = std::move(sv);
    }

    // Evaluate the macro body
    InterpreterVal result = eval(md->getBody(), env);
    --evalDepth_;

    if (!result.isSyntax()) {
        error(loc, "macro '" + macroName + "' must return a Syntax value");
        return nullptr;
    }

    return syntaxToExpr(result, loc);
}

// ─────────────────────────────────────────────────────────────────────────────
// Interpreter: eval
// ─────────────────────────────────────────────────────────────────────────────

InterpreterVal MacroExpander::eval(ast::Expr* expr, Env& env) {
    if (!expr) return InterpreterVal::makeUnit();

    // Literals
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr)) {
        switch (lit->getType()) {
        case ast::LiteralExpr::LiteralType::Int:
            return InterpreterVal::makeInt(std::stoll(lit->getValue()));
        case ast::LiteralExpr::LiteralType::Float:
            return InterpreterVal::makeFloat(std::stod(lit->getValue()));
        case ast::LiteralExpr::LiteralType::Bool:
            return InterpreterVal::makeBool(lit->getValue() == "true");
        case ast::LiteralExpr::LiteralType::String:
            return InterpreterVal::makeStr(lit->getValue());
        default:
            return InterpreterVal::makeUnit();
        }
    }

    // Variable lookup
    if (auto* var = dynamic_cast<ast::VariableExpr*>(expr)) {
        auto it = env.find(var->getName());
        if (it != env.end()) return it->second;
        // Could be a Syntax atom for unrecognised identifiers
        auto sn = makeSNode("atom");
        sn->strVal = var->getName();
        return InterpreterVal::makeSyntax(sn);
    }

    // Quote: lift expression to Syntax
    if (auto* q = dynamic_cast<ast::QuoteExpr*>(expr)) {
        return exprToSyntax(q->getQuoted(), env);
    }

    // Unquote: evaluate inner to get a Syntax value
    if (auto* uq = dynamic_cast<ast::UnquoteExpr*>(expr)) {
        return eval(uq->getInner(), env);
    }

    // Binary expression
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        auto L = eval(bin->getLeft(), env);
        auto R = eval(bin->getRight(), env);
        switch (bin->getOp()) {
        case ast::BinaryExpr::Op::Add:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeInt(L.intVal + R.intVal);
            if (L.tag == InterpreterVal::Tag::Float && R.tag == InterpreterVal::Tag::Float)
                return InterpreterVal::makeFloat(L.floatVal + R.floatVal);
            if (L.tag == InterpreterVal::Tag::String && R.tag == InterpreterVal::Tag::String)
                return InterpreterVal::makeStr(L.strVal + R.strVal);
            break;
        case ast::BinaryExpr::Op::Sub:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeInt(L.intVal - R.intVal);
            break;
        case ast::BinaryExpr::Op::Mul:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeInt(L.intVal * R.intVal);
            break;
        case ast::BinaryExpr::Op::Div:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int && R.intVal != 0)
                return InterpreterVal::makeInt(L.intVal / R.intVal);
            break;
        case ast::BinaryExpr::Op::Mod:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int && R.intVal != 0)
                return InterpreterVal::makeInt(L.intVal % R.intVal);
            break;
        case ast::BinaryExpr::Op::Eq:
            if (L.tag == R.tag) {
                if (L.tag == InterpreterVal::Tag::Int)   return InterpreterVal::makeBool(L.intVal == R.intVal);
                if (L.tag == InterpreterVal::Tag::Bool)  return InterpreterVal::makeBool(L.boolVal == R.boolVal);
                if (L.tag == InterpreterVal::Tag::String) return InterpreterVal::makeBool(L.strVal == R.strVal);
            }
            return InterpreterVal::makeBool(false);
        case ast::BinaryExpr::Op::Ne:
            if (L.tag == R.tag) {
                if (L.tag == InterpreterVal::Tag::Int)   return InterpreterVal::makeBool(L.intVal != R.intVal);
                if (L.tag == InterpreterVal::Tag::Bool)  return InterpreterVal::makeBool(L.boolVal != R.boolVal);
                if (L.tag == InterpreterVal::Tag::String) return InterpreterVal::makeBool(L.strVal != R.strVal);
            }
            return InterpreterVal::makeBool(true);
        case ast::BinaryExpr::Op::Lt:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeBool(L.intVal < R.intVal);
            break;
        case ast::BinaryExpr::Op::Le:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeBool(L.intVal <= R.intVal);
            break;
        case ast::BinaryExpr::Op::Gt:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeBool(L.intVal > R.intVal);
            break;
        case ast::BinaryExpr::Op::Ge:
            if (L.tag == InterpreterVal::Tag::Int && R.tag == InterpreterVal::Tag::Int)
                return InterpreterVal::makeBool(L.intVal >= R.intVal);
            break;
        case ast::BinaryExpr::Op::And:
            if (L.tag == InterpreterVal::Tag::Bool && R.tag == InterpreterVal::Tag::Bool)
                return InterpreterVal::makeBool(L.boolVal && R.boolVal);
            break;
        case ast::BinaryExpr::Op::Or:
            if (L.tag == InterpreterVal::Tag::Bool && R.tag == InterpreterVal::Tag::Bool)
                return InterpreterVal::makeBool(L.boolVal || R.boolVal);
            break;
        }
        return InterpreterVal::makeUnit();
    }

    // Unary expression
    if (auto* un = dynamic_cast<ast::UnaryExpr*>(expr)) {
        auto V = eval(un->getOperand(), env);
        if (un->getOp() == ast::UnaryExpr::Op::Neg && V.tag == InterpreterVal::Tag::Int)
            return InterpreterVal::makeInt(-V.intVal);
        if (un->getOp() == ast::UnaryExpr::Op::Not && V.tag == InterpreterVal::Tag::Bool)
            return InterpreterVal::makeBool(!V.boolVal);
        return InterpreterVal::makeUnit();
    }

    // If expression
    if (auto* ie = dynamic_cast<ast::IfExpr*>(expr)) {
        auto cond = eval(ie->getCondition(), env);
        bool taken = (cond.tag == InterpreterVal::Tag::Bool) ? cond.boolVal : false;
        if (taken) return eval(ie->getThenBranch(), env);
        if (ie->getElseBranch()) return eval(ie->getElseBranch(), env);
        return InterpreterVal::makeUnit();
    }

    // Block expression
    if (auto* blk = dynamic_cast<ast::BlockExpr*>(expr)) {
        return evalStmts(blk->getStatements(), env);
    }

    // Array literal
    if (auto* arr = dynamic_cast<ast::ArrayLiteralExpr*>(expr)) {
        std::vector<InterpreterVal> elems;
        for (const auto& e : arr->getElements()) {
            elems.push_back(eval(e.get(), env));
        }
        return InterpreterVal::makeArray(std::move(elems));
    }

    // Record literal
    if (auto* rec = dynamic_cast<ast::RecordLiteralExpr*>(expr)) {
        InterpreterVal v;
        v.tag = InterpreterVal::Tag::Record;
        for (const auto& f : rec->getFields()) {
            v.recordVal[f.name] = eval(f.value.get(), env);
        }
        return v;
    }

    // Field access
    if (auto* fa = dynamic_cast<ast::FieldAccessExpr*>(expr)) {
        auto base = eval(fa->getRecord(), env);
        if (base.tag == InterpreterVal::Tag::Record) {
            auto it = base.recordVal.find(fa->getFieldName());
            if (it != base.recordVal.end()) return it->second;
        }
        return InterpreterVal::makeUnit();
    }

    // Array indexing
    if (auto* ai = dynamic_cast<ast::ArrayIndexExpr*>(expr)) {
        auto base = eval(ai->getArray(), env);
        auto idx  = eval(ai->getIndex(), env);
        if (base.tag == InterpreterVal::Tag::Array && idx.tag == InterpreterVal::Tag::Int) {
            int64_t i = idx.intVal;
            if (i >= 0 && i < (int64_t)base.arrayVal.size())
                return base.arrayVal[(size_t)i];
        }
        return InterpreterVal::makeUnit();
    }

    // Function call
    if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(expr)) {
        const std::string& name = call->getName();

        // Nested macro call?
        if (macros_.count(name)) {
            auto expanded = expandMacroCall(name, call->getArgs(), call->getLocation());
            if (expanded) {
                // The expanded expr is an AST node. We need to evaluate it.
                return exprToSyntax(expanded.get(), env);
            }
            return InterpreterVal::makeUnit();
        }

        // Evaluate arguments
        std::vector<InterpreterVal> argVals;
        for (const auto& a : call->getArgs()) {
            argVals.push_back(eval(a.get(), env));
        }

        return evalBuiltin(name, argVals, call->getLocation());
    }

    // Match expression — used for Syntax ADT dispatch
    if (auto* me = dynamic_cast<ast::MatchExpr*>(expr)) {
        auto scrutinee = eval(me->getMatchedExpr(), env);
        for (const auto& mc : me->getCases()) {
            if (!mc) continue;
            ast::Pattern* pat = mc->getPattern();
            if (!pat) continue;

            // Wildcard: always matches
            if (dynamic_cast<ast::WildcardPattern*>(pat)) {
                return eval(mc->getBody(), env);
            }

            // Variable pattern: bind and evaluate
            if (auto* vp = dynamic_cast<ast::VariablePattern*>(pat)) {
                Env newEnv = env;
                newEnv[vp->getName()] = scrutinee;
                return eval(mc->getBody(), newEnv);
            }

            // Constructor pattern: match Syntax ADT constructors
            if (auto* cp = dynamic_cast<ast::ConstructorPattern*>(pat)) {
                const std::string& ctorName = cp->getConstructorName();
                if (!scrutinee.isSyntax()) continue;
                const auto& sn = scrutinee.syntaxVal;
                bool matches = false;
                if (ctorName == "SAtom" && sn->kind == "atom") matches = true;
                else if (ctorName == "SInt"  && sn->kind == "int")  matches = true;
                else if (ctorName == "SStr"  && sn->kind == "str")  matches = true;
                else if (ctorName == "SBool" && sn->kind == "bool") matches = true;
                else if (ctorName == "SList" && sn->kind == "list") matches = true;
                else if (ctorName == "SNode" && sn->kind == "node") matches = true;
                if (matches) {
                    Env newEnv = env;
                    const auto& subPats = cp->getArguments();
                    // Bind sub-patterns to Syntax contents
                    if (ctorName == "SAtom" && subPats.size() == 1) {
                        if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[0].get())) {
                            newEnv[vsp->getName()] = InterpreterVal::makeStr(sn->strVal);
                        }
                    } else if ((ctorName == "SInt") && subPats.size() == 1) {
                        if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[0].get())) {
                            newEnv[vsp->getName()] = InterpreterVal::makeInt(sn->intVal);
                        }
                    } else if ((ctorName == "SStr") && subPats.size() == 1) {
                        if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[0].get())) {
                            newEnv[vsp->getName()] = InterpreterVal::makeStr(sn->strVal);
                        }
                    } else if ((ctorName == "SBool") && subPats.size() == 1) {
                        if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[0].get())) {
                            newEnv[vsp->getName()] = InterpreterVal::makeBool(sn->boolVal);
                        }
                    } else if ((ctorName == "SNode") && subPats.size() >= 1) {
                        if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[0].get())) {
                            newEnv[vsp->getName()] = InterpreterVal::makeStr(sn->nodeTag);
                        }
                        if (subPats.size() >= 2) {
                            if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[1].get())) {
                                // children as an Array of Syntax
                                std::vector<InterpreterVal> childVals;
                                for (const auto& ch : sn->children) {
                                    InterpreterVal cv;
                                    cv.tag = InterpreterVal::Tag::Syntax;
                                    cv.syntaxVal = ch;
                                    childVals.push_back(std::move(cv));
                                }
                                newEnv[vsp->getName()] = InterpreterVal::makeArray(std::move(childVals));
                            }
                        }
                    } else if ((ctorName == "SList") && subPats.size() == 1) {
                        if (auto* vsp = dynamic_cast<ast::VariablePattern*>(subPats[0].get())) {
                            std::vector<InterpreterVal> childVals;
                            for (const auto& ch : sn->children) {
                                InterpreterVal cv;
                                cv.tag = InterpreterVal::Tag::Syntax;
                                cv.syntaxVal = ch;
                                childVals.push_back(std::move(cv));
                            }
                            newEnv[vsp->getName()] = InterpreterVal::makeArray(std::move(childVals));
                        }
                    }
                    return eval(mc->getBody(), newEnv);
                }
            }

            // Literal pattern
            if (auto* lp = dynamic_cast<ast::LiteralPattern*>(pat)) {
                bool matches = false;
                auto* lit = lp->getLiteral();
                if (lit) {
                    if (scrutinee.tag == InterpreterVal::Tag::Int && lit->getType() == ast::LiteralExpr::LiteralType::Int)
                        matches = (scrutinee.intVal == std::stoll(lit->getValue()));
                    else if (scrutinee.tag == InterpreterVal::Tag::Bool && lit->getType() == ast::LiteralExpr::LiteralType::Bool)
                        matches = (scrutinee.boolVal == (lit->getValue() == "true"));
                    else if (scrutinee.tag == InterpreterVal::Tag::String && lit->getType() == ast::LiteralExpr::LiteralType::String)
                        matches = (scrutinee.strVal == lit->getValue());
                }
                if (matches) return eval(mc->getBody(), env);
            }
        }
        return InterpreterVal::makeUnit();
    }

    return InterpreterVal::makeUnit();
}

InterpreterVal MacroExpander::evalStmts(
        const std::vector<std::unique_ptr<ast::Stmt>>& stmts, Env& env) {
    InterpreterVal last = InterpreterVal::makeUnit();
    for (const auto& stmt : stmts) {
        if (!stmt) continue;
        if (auto* ret = dynamic_cast<ast::ReturnStmt*>(stmt.get())) {
            if (ret->getValue()) return eval(ret->getValue(), env);
            return InterpreterVal::makeUnit();
        }
        if (auto* vd = dynamic_cast<ast::VariableDecl*>(stmt.get())) {
            InterpreterVal val = vd->getInitializer()
                ? eval(vd->getInitializer(), env)
                : InterpreterVal::makeUnit();
            env[vd->getName()] = std::move(val);
            continue;
        }
        if (auto* assign = dynamic_cast<ast::AssignmentStmt*>(stmt.get())) {
            InterpreterVal val = eval(assign->getValue(), env);
            if (auto* varTarget = dynamic_cast<ast::VariableExpr*>(assign->getTarget())) {
                env[varTarget->getName()] = std::move(val);
            }
            continue;
        }
        if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt.get())) {
            last = eval(es->getExpr(), env);
            continue;
        }
        if (auto* is = dynamic_cast<ast::IfStmt*>(stmt.get())) {
            auto cond = eval(is->getCondition(), env);
            bool taken = (cond.tag == InterpreterVal::Tag::Bool) ? cond.boolVal : false;
            ast::Stmt* branch = taken ? is->getThenBranch() : is->getElseBranch();
            if (branch) {
                if (auto* innerEs = dynamic_cast<ast::ExprStmt*>(branch)) {
                    last = eval(innerEs->getExpr(), env);
                } else if (auto* innerRet = dynamic_cast<ast::ReturnStmt*>(branch)) {
                    if (innerRet->getValue()) return eval(innerRet->getValue(), env);
                    return InterpreterVal::makeUnit();
                } else if (auto* innerVd = dynamic_cast<ast::VariableDecl*>(branch)) {
                    if (innerVd->getInitializer()) env[innerVd->getName()] = eval(innerVd->getInitializer(), env);
                }
            }
            continue;
        }
    }
    return last;
}

// ─────────────────────────────────────────────────────────────────────────────
// Built-in functions available inside macro bodies
// ─────────────────────────────────────────────────────────────────────────────

InterpreterVal MacroExpander::evalBuiltin(
        const std::string& name,
        const std::vector<InterpreterVal>& args,
        const SourceLocation& loc) {

    // SAtom(str), SInt(n), SStr(s), SBool(b) — construct Syntax values
    if (name == "SAtom" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::String) {
        auto sn = makeSNode("atom"); sn->strVal = args[0].strVal;
        return InterpreterVal::makeSyntax(sn);
    }
    if (name == "SInt" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::Int) {
        auto sn = makeSNode("int"); sn->intVal = args[0].intVal;
        return InterpreterVal::makeSyntax(sn);
    }
    if (name == "SStr" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::String) {
        auto sn = makeSNode("str"); sn->strVal = args[0].strVal;
        return InterpreterVal::makeSyntax(sn);
    }
    if (name == "SBool" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::Bool) {
        auto sn = makeSNode("bool"); sn->boolVal = args[0].boolVal;
        return InterpreterVal::makeSyntax(sn);
    }
    if (name == "SList" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::Array) {
        auto sn = makeSNode("list");
        for (const auto& elem : args[0].arrayVal) {
            if (elem.isSyntax()) sn->children.push_back(elem.syntaxVal);
        }
        return InterpreterVal::makeSyntax(sn);
    }
    if (name == "SNode" && args.size() == 2 &&
        args[0].tag == InterpreterVal::Tag::String &&
        args[1].tag == InterpreterVal::Tag::Array) {
        auto sn = makeSNode("node"); sn->nodeTag = args[0].strVal;
        for (const auto& elem : args[1].arrayVal) {
            if (elem.isSyntax()) sn->children.push_back(elem.syntaxVal);
        }
        return InterpreterVal::makeSyntax(sn);
    }

    // Syntax predicates
    if (name == "isSAtom" && args.size() == 1)
        return InterpreterVal::makeBool(args[0].isSyntax() && args[0].syntaxVal->kind == "atom");
    if (name == "isSInt"  && args.size() == 1)
        return InterpreterVal::makeBool(args[0].isSyntax() && args[0].syntaxVal->kind == "int");
    if (name == "isSStr"  && args.size() == 1)
        return InterpreterVal::makeBool(args[0].isSyntax() && args[0].syntaxVal->kind == "str");
    if (name == "isSBool" && args.size() == 1)
        return InterpreterVal::makeBool(args[0].isSyntax() && args[0].syntaxVal->kind == "bool");
    if (name == "isSNode" && args.size() == 1)
        return InterpreterVal::makeBool(args[0].isSyntax() && args[0].syntaxVal->kind == "node");
    if (name == "isSList" && args.size() == 1)
        return InterpreterVal::makeBool(args[0].isSyntax() && args[0].syntaxVal->kind == "list");

    // Syntax accessors
    if (name == "atomName" && args.size() == 1 && args[0].isSyntax())
        return InterpreterVal::makeStr(args[0].syntaxVal->strVal);
    if (name == "nodeTag" && args.size() == 1 && args[0].isSyntax())
        return InterpreterVal::makeStr(args[0].syntaxVal->nodeTag);
    if (name == "nodeChildren" && args.size() == 1 && args[0].isSyntax()) {
        std::vector<InterpreterVal> childVals;
        for (const auto& ch : args[0].syntaxVal->children) {
            childVals.push_back(InterpreterVal::makeSyntax(ch));
        }
        return InterpreterVal::makeArray(std::move(childVals));
    }
    if (name == "listItems" && args.size() == 1 && args[0].isSyntax()) {
        std::vector<InterpreterVal> childVals;
        for (const auto& ch : args[0].syntaxVal->children) {
            childVals.push_back(InterpreterVal::makeSyntax(ch));
        }
        return InterpreterVal::makeArray(std::move(childVals));
    }
    if (name == "intVal" && args.size() == 1 && args[0].isSyntax())
        return InterpreterVal::makeInt(args[0].syntaxVal->intVal);
    if (name == "strVal" && args.size() == 1 && args[0].isSyntax())
        return InterpreterVal::makeStr(args[0].syntaxVal->strVal);
    if (name == "boolVal" && args.size() == 1 && args[0].isSyntax())
        return InterpreterVal::makeBool(args[0].syntaxVal->boolVal);

    // String builtins
    if (name == "intToString" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::Int)
        return InterpreterVal::makeStr(std::to_string(args[0].intVal));
    if (name == "length" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::String)
        return InterpreterVal::makeInt((int64_t)args[0].strVal.size());
    if (name == "length" && args.size() == 1 && args[0].tag == InterpreterVal::Tag::Array)
        return InterpreterVal::makeInt((int64_t)args[0].arrayVal.size());

    // Array builtins
    if (name == "concat" && args.size() == 2 &&
        args[0].tag == InterpreterVal::Tag::Array && args[1].tag == InterpreterVal::Tag::Array) {
        auto combined = args[0].arrayVal;
        combined.insert(combined.end(), args[1].arrayVal.begin(), args[1].arrayVal.end());
        return InterpreterVal::makeArray(std::move(combined));
    }

    // gensym(base) → SAtom with a unique identifier (hygienic name generation)
    if (name == "gensym") {
        std::string base = (args.size() == 1 && args[0].tag == InterpreterVal::Tag::String)
                           ? args[0].strVal : "tmp";
        auto sn = makeSNode("atom"); sn->strVal = gensym(base);
        return InterpreterVal::makeSyntax(sn);
    }

    // Not a recognized builtin
    error(loc, "unknown function '" + name + "' in macro body");
    return InterpreterVal::makeUnit();
}

// ─────────────────────────────────────────────────────────────────────────────
// exprToSyntax: AST expression → Syntax value
// ─────────────────────────────────────────────────────────────────────────────

InterpreterVal MacroExpander::exprToSyntax(ast::Expr* expr, Env& env) {
    if (!expr) {
        auto sn = makeSNode("atom"); sn->strVal = "unit";
        return InterpreterVal::makeSyntax(sn);
    }

    // UnquoteExpr: evaluate the inner expression to get the spliced Syntax
    if (auto* uq = dynamic_cast<ast::UnquoteExpr*>(expr)) {
        return eval(uq->getInner(), env);
    }

    // Literal
    if (auto* lit = dynamic_cast<ast::LiteralExpr*>(expr)) {
        switch (lit->getType()) {
        case ast::LiteralExpr::LiteralType::Int: {
            auto sn = makeSNode("int");
            sn->intVal = std::stoll(lit->getValue());
            return InterpreterVal::makeSyntax(sn);
        }
        case ast::LiteralExpr::LiteralType::Float: {
            auto sn = makeSNode("float");
            sn->strVal = lit->getValue();
            return InterpreterVal::makeSyntax(sn);
        }
        case ast::LiteralExpr::LiteralType::Bool: {
            auto sn = makeSNode("bool");
            sn->boolVal = (lit->getValue() == "true");
            return InterpreterVal::makeSyntax(sn);
        }
        case ast::LiteralExpr::LiteralType::String: {
            auto sn = makeSNode("str");
            sn->strVal = lit->getValue();
            return InterpreterVal::makeSyntax(sn);
        }
        default: {
            auto sn = makeSNode("atom"); sn->strVal = "null";
            return InterpreterVal::makeSyntax(sn);
        }
        }
    }

    // Variable
    if (auto* v = dynamic_cast<ast::VariableExpr*>(expr)) {
        // Check if this is a local variable holding a Syntax value (unquote splice)
        auto it = env.find(v->getName());
        if (it != env.end() && it->second.isSyntax()) {
            return it->second;
        }
        // Otherwise produce an atom
        auto sn = makeSNode("atom");
        sn->strVal = v->getName();
        return InterpreterVal::makeSyntax(sn);
    }

    // Binary expression
    if (auto* bin = dynamic_cast<ast::BinaryExpr*>(expr)) {
        auto sn = makeSNode("node");
        sn->nodeTag = opToStr(bin->getOp());
        sn->children.push_back(exprToSyntax(bin->getLeft(), env).syntaxVal);
        sn->children.push_back(exprToSyntax(bin->getRight(), env).syntaxVal);
        return InterpreterVal::makeSyntax(sn);
    }

    // Unary expression
    if (auto* un = dynamic_cast<ast::UnaryExpr*>(expr)) {
        auto sn = makeSNode("node");
        sn->nodeTag = (un->getOp() == ast::UnaryExpr::Op::Not) ? "!" : "-unary";
        sn->children.push_back(exprToSyntax(un->getOperand(), env).syntaxVal);
        return InterpreterVal::makeSyntax(sn);
    }

    // Function call
    if (auto* call = dynamic_cast<ast::FunctionCallExpr*>(expr)) {
        auto sn = makeSNode("node");
        sn->nodeTag = "call";
        auto nameSn = makeSNode("atom"); nameSn->strVal = call->getName();
        sn->children.push_back(nameSn);
        for (const auto& arg : call->getArgs()) {
            auto argSv = exprToSyntax(arg.get(), env);
            if (argSv.isSyntax()) sn->children.push_back(argSv.syntaxVal);
        }
        return InterpreterVal::makeSyntax(sn);
    }

    // If expression
    if (auto* ie = dynamic_cast<ast::IfExpr*>(expr)) {
        auto sn = makeSNode("node");
        sn->nodeTag = "if";
        sn->children.push_back(exprToSyntax(ie->getCondition(), env).syntaxVal);
        sn->children.push_back(exprToSyntax(ie->getThenBranch(), env).syntaxVal);
        if (ie->getElseBranch())
            sn->children.push_back(exprToSyntax(ie->getElseBranch(), env).syntaxVal);
        return InterpreterVal::makeSyntax(sn);
    }

    // Block expression
    if (auto* blk = dynamic_cast<ast::BlockExpr*>(expr)) {
        auto sn = makeSNode("node");
        sn->nodeTag = "block";
        for (const auto& stmt : blk->getStatements()) {
            if (!stmt) continue;
            if (auto* es = dynamic_cast<ast::ExprStmt*>(stmt.get())) {
                auto sv = exprToSyntax(es->getExpr(), env);
                if (sv.isSyntax()) sn->children.push_back(sv.syntaxVal);
            }
        }
        return InterpreterVal::makeSyntax(sn);
    }

    // Array literal
    if (auto* arr = dynamic_cast<ast::ArrayLiteralExpr*>(expr)) {
        auto sn = makeSNode("list");
        for (const auto& e : arr->getElements()) {
            auto sv = exprToSyntax(e.get(), env);
            if (sv.isSyntax()) sn->children.push_back(sv.syntaxVal);
        }
        return InterpreterVal::makeSyntax(sn);
    }

    // Fallback: atom with node type
    auto sn = makeSNode("atom");
    sn->strVal = expr->getNodeType();
    return InterpreterVal::makeSyntax(sn);
}

// ─────────────────────────────────────────────────────────────────────────────
// syntaxToExpr: Syntax value → AST expression
// ─────────────────────────────────────────────────────────────────────────────

std::unique_ptr<ast::Expr> MacroExpander::syntaxToExpr(
        const InterpreterVal& sv, const SourceLocation& loc) {
    if (!sv.isSyntax()) {
        // Convert primitive values directly
        if (sv.tag == InterpreterVal::Tag::Int)
            return std::make_unique<ast::LiteralExpr>(
                loc, ast::LiteralExpr::LiteralType::Int, std::to_string(sv.intVal));
        if (sv.tag == InterpreterVal::Tag::Bool)
            return std::make_unique<ast::LiteralExpr>(
                loc, ast::LiteralExpr::LiteralType::Bool, sv.boolVal ? "true" : "false");
        if (sv.tag == InterpreterVal::Tag::String)
            return std::make_unique<ast::LiteralExpr>(
                loc, ast::LiteralExpr::LiteralType::String, sv.strVal);
        error(loc, "macro returned a non-Syntax, non-literal value");
        return std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Int, "0");
    }

    const auto& sn = *sv.syntaxVal;

    if (sn.kind == "atom") {
        if (sn.strVal == "true")
            return std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Bool, "true");
        if (sn.strVal == "false")
            return std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Bool, "false");
        return std::make_unique<ast::VariableExpr>(loc, sn.strVal);
    }

    if (sn.kind == "int")
        return std::make_unique<ast::LiteralExpr>(
            loc, ast::LiteralExpr::LiteralType::Int, std::to_string(sn.intVal));

    if (sn.kind == "str")
        return std::make_unique<ast::LiteralExpr>(
            loc, ast::LiteralExpr::LiteralType::String, sn.strVal);

    if (sn.kind == "bool")
        return std::make_unique<ast::LiteralExpr>(
            loc, ast::LiteralExpr::LiteralType::Bool, sn.boolVal ? "true" : "false");

    if (sn.kind == "float")
        return std::make_unique<ast::LiteralExpr>(
            loc, ast::LiteralExpr::LiteralType::Float, sn.strVal);

    if (sn.kind == "node") {
        const std::string& tag = sn.nodeTag;

        // Binary operator node
        if (tag == "+" || tag == "-" || tag == "*" || tag == "/" || tag == "%" ||
            tag == "==" || tag == "!=" || tag == "<" || tag == "<=" || tag == ">" || tag == ">=" ||
            tag == "&&" || tag == "||") {
            if (sn.children.size() >= 2) {
                auto L = syntaxToExpr(InterpreterVal::makeSyntax(sn.children[0]), loc);
                auto R = syntaxToExpr(InterpreterVal::makeSyntax(sn.children[1]), loc);
                return std::make_unique<ast::BinaryExpr>(loc, strToOp(tag), std::move(L), std::move(R));
            }
        }

        // Function call node: "call" with first child = atom(name), rest = args
        if (tag == "call" && !sn.children.empty()) {
            const std::string& calleeName = sn.children[0]->strVal;
            std::vector<std::unique_ptr<ast::Expr>> args;
            for (size_t i = 1; i < sn.children.size(); ++i) {
                args.push_back(syntaxToExpr(InterpreterVal::makeSyntax(sn.children[i]), loc));
            }
            return std::make_unique<ast::FunctionCallExpr>(loc, calleeName, std::move(args));
        }

        // If node: "if" with children [cond, then, else?]
        if (tag == "if" && sn.children.size() >= 2) {
            auto cond   = syntaxToExpr(InterpreterVal::makeSyntax(sn.children[0]), loc);
            auto thenBr = syntaxToExpr(InterpreterVal::makeSyntax(sn.children[1]), loc);
            std::unique_ptr<ast::Expr> elseBr;
            if (sn.children.size() >= 3)
                elseBr = syntaxToExpr(InterpreterVal::makeSyntax(sn.children[2]), loc);
            else
                elseBr = std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Int, "0");
            return std::make_unique<ast::IfExpr>(loc, std::move(cond),
                                                  std::move(thenBr), std::move(elseBr));
        }

        // Block node
        if (tag == "block") {
            std::vector<std::unique_ptr<ast::Stmt>> stmts;
            for (size_t i = 0; i < sn.children.size(); ++i) {
                bool isLast = (i == sn.children.size() - 1);
                auto child = syntaxToExpr(InterpreterVal::makeSyntax(sn.children[i]), loc);
                if (isLast) {
                    stmts.push_back(std::make_unique<ast::ExprStmt>(loc, std::move(child)));
                } else {
                    stmts.push_back(std::make_unique<ast::ExprStmt>(loc, std::move(child)));
                }
            }
            return std::make_unique<ast::BlockExpr>(loc, std::move(stmts), nullptr);
        }

        // Fallback: treat as variable
        return std::make_unique<ast::VariableExpr>(loc, tag);
    }

    if (sn.kind == "list") {
        // Treat as array literal
        std::vector<std::unique_ptr<ast::Expr>> elems;
        for (const auto& ch : sn.children) {
            elems.push_back(syntaxToExpr(InterpreterVal::makeSyntax(ch), loc));
        }
        return std::make_unique<ast::ArrayLiteralExpr>(loc, std::move(elems));
    }

    // Unknown kind — produce 0
    return std::make_unique<ast::LiteralExpr>(loc, ast::LiteralExpr::LiteralType::Int, "0");
}

} // namespace macro
} // namespace first
