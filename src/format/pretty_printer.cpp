#include "first/format/pretty_printer.h"
#include "first/ast/expressions.h"
#include "first/ast/statements.h"
#include "first/ast/patterns.h"
#include "first/ast/match_case.h"
#include "first/ast/types.h"
#include <sstream>

using namespace first::ast;

namespace first {

// ── Type formatting ──────────────────────────────────────────────────────────

std::string PrettyPrinter::formatType(const Type* t) {
    if (!t) return "?";
    const std::string nt = t->getNodeType();

    if (nt == "PrimitiveType") {
        auto* p = static_cast<const PrimitiveType*>(t);
        switch (p->getKind()) {
            case PrimitiveType::Kind::Int:      return "Int";
            case PrimitiveType::Kind::Float:    return "Float";
            case PrimitiveType::Kind::Bool:     return "Bool";
            case PrimitiveType::Kind::String:   return "String";
            case PrimitiveType::Kind::Char:     return "Char";
            case PrimitiveType::Kind::Unit:     return "Unit";
            case PrimitiveType::Kind::Null:     return "Null";
            case PrimitiveType::Kind::ArrayBuf: return "ArrayBuf";
        }
    }
    if (nt == "GenericType") {
        return static_cast<const GenericType*>(t)->getName();
    }
    if (nt == "ParameterizedType") {
        auto* p = static_cast<const ParameterizedType*>(t);
        std::string s = p->getBaseName();
        if (!p->getTypeArgs().empty()) {
            s += "<";
            for (size_t i = 0; i < p->getTypeArgs().size(); ++i) {
                if (i) s += ", ";
                s += formatType(p->getTypeArgs()[i].get());
            }
            s += ">";
        }
        return s;
    }
    if (nt == "ArrayType") {
        return formatType(static_cast<const ArrayType*>(t)->getElementType()) + "[]";
    }
    if (nt == "EqType") {
        auto* e = static_cast<const EqType*>(t);
        return "Eq(" + formatExpr(e->getLhs()) + ", " + formatExpr(e->getRhs()) + ")";
    }
    if (nt == "RefinementType") {
        auto* r = static_cast<const RefinementType*>(t);
        return "{" + r->getVariableName() + ": " + formatType(r->getBaseType()) +
               " | " + formatExpr(r->getPredicate()) + "}";
    }
    if (nt == "FunctionType" || nt == "InteractionType") {
        auto* f = static_cast<const FunctionType*>(t);
        std::string s = f->isInteraction() ? "interaction(" : "function(";
        for (size_t i = 0; i < f->getParamTypes().size(); ++i) {
            if (i) s += ", ";
            s += formatType(f->getParamTypes()[i].get());
        }
        s += ") -> " + formatType(f->getReturnType());
        return s;
    }
    if (nt == "ADTType") {
        auto* a = static_cast<const ADTType*>(t);
        std::string s;
        for (size_t i = 0; i < a->getConstructors().size(); ++i) {
            if (i) s += " | ";
            auto& ctor = a->getConstructors()[i];
            s += ctor->getName();
            if (!ctor->getArgumentTypes().empty()) {
                s += "(";
                for (size_t j = 0; j < ctor->getArgumentTypes().size(); ++j) {
                    if (j) s += ", ";
                    s += formatType(ctor->getArgumentTypes()[j].get());
                }
                s += ")";
            }
        }
        return s;
    }
    if (nt == "DependentFunctionType") {
        auto* d = static_cast<const DependentFunctionType*>(t);
        return "(" + d->getParamName() + ": " + formatType(d->getParamType()) +
               ") -> " + formatType(d->getReturnType());
    }
    if (nt == "DependentPairType") {
        auto* d = static_cast<const DependentPairType*>(t);
        return "(" + d->getVarName() + ": " + formatType(d->getVarType()) +
               ") * " + formatType(d->getBodyType());
    }
    if (nt == "ForallType") {
        auto* f = static_cast<const ForallType*>(t);
        std::string s = "forall ";
        for (size_t i = 0; i < f->getTypeVars().size(); ++i) {
            if (i) s += " ";
            s += f->getTypeVars()[i];
        }
        s += ". " + formatType(f->getBodyType());
        return s;
    }
    if (nt == "ExistentialType") {
        auto* e = static_cast<const ExistentialType*>(t);
        return "exists " + e->getVarName() + ": " + formatType(e->getVarType()) +
               ". " + formatType(e->getBodyType());
    }
    if (nt == "PropType") return "Prop";
    if (nt == "UniverseType") {
        auto* u = static_cast<const UniverseType*>(t);
        return u->getLevel().empty() ? "Type" : "Type " + u->getLevel();
    }
    if (nt == "IndexedType") {
        auto* idx = static_cast<const IndexedType*>(t);
        std::string s = formatType(idx->getBaseType()) + "[";
        for (size_t i = 0; i < idx->getIndices().size(); ++i) {
            if (i) s += ", ";
            s += formatExpr(idx->getIndices()[i].get());
        }
        s += "]";
        return s;
    }
    if (nt == "RecordType") {
        auto* r = static_cast<const RecordType*>(t);
        std::string s = "{";
        for (size_t i = 0; i < r->getFields().size(); ++i) {
            if (i) s += ", ";
            auto& f = r->getFields()[i];
            s += f->getName() + ": " + formatType(f->getType());
        }
        s += "}";
        return s;
    }
    return "/* TODO: " + nt + " */";
}

// ── Expression formatting ────────────────────────────────────────────────────

std::string PrettyPrinter::formatExpr(const Expr* e) {
    if (!e) return "?";
    const std::string nt = e->getNodeType();

    if (nt == "LiteralExpr") {
        auto* l = static_cast<const LiteralExpr*>(e);
        if (l->getType() == LiteralExpr::LiteralType::String)
            return "\"" + l->getValue() + "\"";
        return l->getValue();
    }
    if (nt == "VariableExpr") {
        return static_cast<const VariableExpr*>(e)->getName();
    }
    if (nt == "BinaryExpr") {
        auto* b = static_cast<const BinaryExpr*>(e);
        std::string op;
        switch (b->getOp()) {
            case BinaryExpr::Op::Add: op = "+"; break;
            case BinaryExpr::Op::Sub: op = "-"; break;
            case BinaryExpr::Op::Mul: op = "*"; break;
            case BinaryExpr::Op::Div: op = "/"; break;
            case BinaryExpr::Op::Mod: op = "%"; break;
            case BinaryExpr::Op::Eq:  op = "=="; break;
            case BinaryExpr::Op::Ne:  op = "!="; break;
            case BinaryExpr::Op::Lt:  op = "<"; break;
            case BinaryExpr::Op::Le:  op = "<="; break;
            case BinaryExpr::Op::Gt:  op = ">"; break;
            case BinaryExpr::Op::Ge:  op = ">="; break;
            case BinaryExpr::Op::And: op = "&&"; break;
            case BinaryExpr::Op::Or:  op = "||"; break;
        }
        return formatExpr(b->getLeft()) + " " + op + " " + formatExpr(b->getRight());
    }
    if (nt == "UnaryExpr") {
        auto* u = static_cast<const UnaryExpr*>(e);
        std::string op = (u->getOp() == UnaryExpr::Op::Neg) ? "-" : "!";
        return op + formatExpr(u->getOperand());
    }
    if (nt == "FunctionCallExpr") {
        auto* f = static_cast<const FunctionCallExpr*>(e);
        std::string s = f->getName() + "(";
        for (size_t i = 0; i < f->getArgs().size(); ++i) {
            if (i) s += ", ";
            s += formatExpr(f->getArgs()[i].get());
        }
        s += ")";
        return s;
    }
    if (nt == "ConstructorExpr") {
        auto* c = static_cast<const ConstructorExpr*>(e);
        std::string s = c->getConstructorName();
        if (!c->getArguments().empty()) {
            s += "(";
            for (size_t i = 0; i < c->getArguments().size(); ++i) {
                if (i) s += ", ";
                s += formatExpr(c->getArguments()[i].get());
            }
            s += ")";
        }
        return s;
    }
    if (nt == "IfExpr") {
        auto* ie = static_cast<const IfExpr*>(e);
        return "if (" + formatExpr(ie->getCondition()) + ") { " +
               formatExpr(ie->getThenBranch()) + " } else { " +
               formatExpr(ie->getElseBranch()) + " }";
    }
    if (nt == "MatchExpr") {
        auto* m = static_cast<const MatchExpr*>(e);
        std::string s = "match " + formatExpr(m->getMatchedExpr()) + " {\n";
        for (auto& c : m->getCases()) {
            s += std::string((indent_ + 1) * 4, ' ');
            s += formatPattern(c->getPattern());
            if (c->hasGuard())
                s += " when " + formatExpr(c->getGuard());
            s += " => " + formatExpr(c->getBody()) + ",\n";
        }
        s += std::string(indent_ * 4, ' ') + "}";
        return s;
    }
    if (nt == "BlockExpr") {
        auto* b = static_cast<const BlockExpr*>(e);
        if (b->getStatements().empty() && !b->hasValueExpr())
            return "{}";
        std::string s = "{\n";
        indent_++;
        for (auto& st : b->getStatements())
            s += std::string(indent_ * 4, ' ') + formatStmt(st.get()) + "\n";
        if (b->hasValueExpr())
            s += std::string(indent_ * 4, ' ') + formatExpr(b->getValueExpr()) + "\n";
        indent_--;
        s += std::string(indent_ * 4, ' ') + "}";
        return s;
    }
    if (nt == "ArrayLiteralExpr") {
        auto* a = static_cast<const ArrayLiteralExpr*>(e);
        std::string s = "[";
        for (size_t i = 0; i < a->getElements().size(); ++i) {
            if (i) s += ", ";
            s += formatExpr(a->getElements()[i].get());
        }
        s += "]";
        return s;
    }
    if (nt == "ArrayIndexExpr") {
        auto* a = static_cast<const ArrayIndexExpr*>(e);
        return formatExpr(a->getArray()) + "[" + formatExpr(a->getIndex()) + "]";
    }
    if (nt == "FieldAccessExpr") {
        auto* f = static_cast<const FieldAccessExpr*>(e);
        return formatExpr(f->getRecord()) + "." + f->getFieldName();
    }
    if (nt == "MethodCallExpr") {
        auto* m = static_cast<const MethodCallExpr*>(e);
        std::string s = formatExpr(m->getReceiver()) + "." + m->getMethodName() + "(";
        for (size_t i = 0; i < m->getArgs().size(); ++i) {
            if (i) s += ", ";
            s += formatExpr(m->getArgs()[i].get());
        }
        s += ")";
        return s;
    }
    if (nt == "LambdaExpr") {
        auto* l = static_cast<const LambdaExpr*>(e);
        std::string s = "function(";
        for (size_t i = 0; i < l->getParameters().size(); ++i) {
            if (i) s += ", ";
            s += formatParam(*l->getParameters()[i]);
        }
        s += ") " + formatBody(l->getBody());
        return s;
    }
    if (nt == "TacticBlockExpr") {
        auto* tb = static_cast<const TacticBlockExpr*>(e);
        return "by " + formatTacticBlock(tb->getTactics());
    }
    if (nt == "RangeExpr") {
        auto* r = static_cast<const RangeExpr*>(e);
        std::string s = formatExpr(r->getStart());
        s += r->isInclusive() ? "..=" : "..";
        s += formatExpr(r->getEnd());
        return s;
    }
    if (nt == "PropagateExpr") {
        return formatExpr(static_cast<const PropagateExpr*>(e)->getOperand()) + "?";
    }
    if (nt == "AsyncExpr") {
        return "async " + formatExpr(static_cast<const AsyncExpr*>(e)->getOperand());
    }
    if (nt == "AwaitExpr") {
        return "await " + formatExpr(static_cast<const AwaitExpr*>(e)->getOperand());
    }
    if (nt == "SpawnExpr") {
        return "spawn " + formatExpr(static_cast<const SpawnExpr*>(e)->getOperand());
    }
    if (nt == "JoinExpr") {
        return "join " + formatExpr(static_cast<const JoinExpr*>(e)->getOperand());
    }
    if (nt == "RecordLiteralExpr") {
        auto* r = static_cast<const RecordLiteralExpr*>(e);
        std::string s = "{";
        for (size_t i = 0; i < r->getFields().size(); ++i) {
            if (i) s += ", ";
            s += r->getFields()[i].name + ": " + formatExpr(r->getFields()[i].value.get());
        }
        s += "}";
        return s;
    }
    if (nt == "ByExpr") {
        auto* b = static_cast<const ByExpr*>(e);
        switch (b->getTactic()) {
            case ByExpr::Tactic::Refl:   return "by refl";
            case ByExpr::Tactic::Decide: return "by decide(" + formatExpr(b->getArg()) + ")";
            case ByExpr::Tactic::Omega:  return "by omega(" + formatExpr(b->getArg()) + ")";
        }
    }
    return "/* TODO: " + nt + " */";
}

// ── Pattern formatting ───────────────────────────────────────────────────────

std::string PrettyPrinter::formatPattern(const Pattern* p) {
    if (!p) return "_";
    const std::string nt = p->getNodeType();
    if (nt == "VariablePattern") return static_cast<const VariablePattern*>(p)->getName();
    if (nt == "WildcardPattern") return "_";
    if (nt == "LiteralPattern") {
        auto* l = static_cast<const LiteralPattern*>(p)->getLiteral();
        if (l->getType() == LiteralExpr::LiteralType::String)
            return "\"" + l->getValue() + "\"";
        return l->getValue();
    }
    if (nt == "ConstructorPattern") {
        auto* c = static_cast<const ConstructorPattern*>(p);
        std::string s = c->getConstructorName();
        if (!c->getArguments().empty()) {
            s += "(";
            for (size_t i = 0; i < c->getArguments().size(); ++i) {
                if (i) s += ", ";
                s += formatPattern(c->getArguments()[i].get());
            }
            s += ")";
        }
        return s;
    }
    if (nt == "RecordPattern") {
        auto* r = static_cast<const RecordPattern*>(p);
        std::string s = "{";
        for (size_t i = 0; i < r->getFields().size(); ++i) {
            if (i) s += ", ";
            s += r->getFields()[i].name + ": " + formatPattern(r->getFields()[i].pattern.get());
        }
        s += "}";
        return s;
    }
    if (nt == "AsPattern") {
        auto* a = static_cast<const AsPattern*>(p);
        return formatPattern(a->getPattern()) + " @ " + a->getName();
    }
    if (nt == "VecNilPattern") return "[]";
    if (nt == "VecConsPattern") {
        auto* v = static_cast<const VecConsPattern*>(p);
        return "[" + v->getHeadName() + " | " + v->getTailName() + "]";
    }
    return "_";
}

// ── Tactic formatting ────────────────────────────────────────────────────────

std::string PrettyPrinter::formatTactic(const TacticNode& t) {
    using K = TacticNode::Kind;
    switch (t.kind) {
        case K::Refl:         return "refl";
        case K::Rfl:          return "rfl";
        case K::Ring:         return "ring";
        case K::Omega:        return "omega";
        case K::Linarith:     return "linarith";
        case K::NormNum:      return "norm_num";
        case K::Decide:       return "decide";
        case K::Assumption:   return "assumption";
        case K::Contradiction: return "contradiction";
        case K::Constructor:  return "constructor";
        case K::Left:         return "left";
        case K::Right:        return "right";
        case K::Sorry:        return "sorry";
        case K::Trivial:      return "trivial";
        case K::Symm:         return "symm";
        case K::Exfalso:      return "exfalso";
        case K::Split:        return "split";
        case K::Congr:        return "congr";
        case K::Discriminate: return "discriminate";
        case K::Contrapose:   return "contrapose";
        case K::PushNeg:      return "push_neg";
        case K::NormCast:     return "norm_cast";
        case K::FieldSimp:    return "field_simp";
        case K::Tauto:        return "tauto";
        case K::Positivity:   return "positivity";
        case K::Aesop:        return "aesop";
        case K::Polyrith:     return "polyrith";
        case K::FunProp:      return "fun_prop";
        case K::GCongr:       return "gcongr";
        case K::Intro: {
            std::string s = "intro";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Apply:
            return "apply " + (t.term ? formatExpr(t.term.get()) : "");
        case K::Exact:
            return "exact " + (t.term ? formatExpr(t.term.get()) : "");
        case K::Simp: {
            std::string s = "simp";
            if (!t.names.empty()) {
                s += " [";
                for (size_t i = 0; i < t.names.size(); ++i) {
                    if (i) s += ", ";
                    s += t.names[i];
                }
                s += "]";
            }
            return s;
        }
        case K::Rewrite: {
            std::string s = "rw ";
            if (t.rwReverse) s += "← ";
            for (size_t i = 0; i < t.rwLemmas.size(); ++i) {
                if (i) s += ", ";
                s += t.rwLemmas[i];
            }
            return s;
        }
        case K::Have:
            return "have " + t.bindName + " : " + formatType(t.type.get()) +
                   " = " + (t.term ? formatExpr(t.term.get()) : "?");
        case K::Show:
            return "show " + formatType(t.type.get());
        case K::Cases:
            return "cases " + (t.names.empty() ? "" : t.names[0]);
        case K::Induction:
            return "induction " + (t.names.empty() ? "" : t.names[0]);
        case K::Injection:
            return "injection " + (t.names.empty() ? "" : t.names[0]);
        case K::Absurd:
            return "absurd " + (t.names.size() > 0 ? t.names[0] : "") +
                   (t.names.size() > 1 ? " " + t.names[1] : "");
        case K::Use:
            return "use " + (t.term ? formatExpr(t.term.get()) : "");
        case K::Obtain: {
            std::string s = "obtain";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::ByContra:
            return "by_contra " + (t.names.empty() ? "" : t.names[0]);
        case K::Specialize: {
            std::string s = "specialize";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Try: {
            std::string s = "try { ";
            s += formatTacticBlock(t.subTactics);
            s += " }";
            // Replace inner { } with just the tactics
            std::string inner;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) inner += "; ";
                inner += formatTactic(t.subTactics[i]);
            }
            return "try { " + inner + "; }";
        }
        case K::Repeat: {
            std::string inner;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) inner += "; ";
                inner += formatTactic(t.subTactics[i]);
            }
            return "repeat { " + inner + "; }";
        }
        case K::FirstBranch: {
            std::string left, right;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) left += "; ";
                left += formatTactic(t.subTactics[i]);
            }
            for (size_t i = 0; i < t.altTactics.size(); ++i) {
                if (i) right += "; ";
                right += formatTactic(t.altTactics[i]);
            }
            return "first { " + left + "; } | { " + right + "; }";
        }
        case K::Seq: {
            std::string l = t.subTactics.size() > 0 ? formatTactic(t.subTactics[0]) : "?";
            std::string r = t.subTactics.size() > 1 ? formatTactic(t.subTactics[1]) : "?";
            return l + " <;> " + r;
        }
        case K::Calc:
            return "calc { /* ... */ }";
        case K::UserDefined:
            return t.names.empty() ? "?" : t.names[0];
        // Hypothesis management
        case K::Clear: {
            std::string s = "clear";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Revert: {
            std::string s = "revert";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Generalize: {
            std::string s = "generalize";
            if (!t.bindName.empty()) s += " " + t.bindName + " :";
            if (t.term) s += " " + formatExpr(t.term.get());
            if (!t.names.empty()) s += " = " + t.names[0];
            return s;
        }
        case K::Subst: {
            std::string s = "subst";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::RenameI: {
            std::string s = "rename_i";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Replace: {
            std::string s = "replace " + t.bindName;
            if (t.type) s += " : " + formatType(t.type.get());
            return s;
        }
        // Rewriting control
        case K::RwAt: {
            std::string s = "rw ";
            if (t.rwReverse) s += "← ";
            for (size_t i = 0; i < t.rwLemmas.size(); ++i) {
                if (i) s += ", ";
                s += t.rwLemmas[i];
            }
            if (!t.bindName.empty()) s += " at " + t.bindName;
            return s;
        }
        case K::SimpOnly: {
            std::string s = "simp only [";
            for (size_t i = 0; i < t.names.size(); ++i) {
                if (i) s += ", ";
                s += t.names[i];
            }
            return s + "]";
        }
        case K::SimpAt: {
            std::string s = t.rwReverse ? "simp only" : "simp";
            if (!t.names.empty()) {
                s += " [";
                for (size_t i = 0; i < t.names.size(); ++i) {
                    if (i) s += ", ";
                    s += t.names[i];
                }
                s += "]";
            }
            s += " at " + (t.bindName.empty() ? "*" : t.bindName);
            return s;
        }
        case K::SimpAll:
            return "simp_all";
        case K::Unfold: {
            std::string s = "unfold";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Delta: {
            std::string s = "delta";
            for (auto& n : t.names) s += " " + n;
            return s;
        }
        case K::Change:
            return "change " + (t.type ? formatType(t.type.get()) : "?");
        case K::Conv: {
            std::string inner;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) inner += "; ";
                inner += formatTactic(t.subTactics[i]);
            }
            return "conv => { " + inner + " }";
        }
        // Pattern matching
        case K::RCases: {
            std::string s = "rcases";
            if (!t.names.empty()) s += " " + t.names[0] + " with (";
            for (size_t i = 1; i < t.names.size(); ++i) {
                if (i > 1) s += ", ";
                s += t.names[i];
            }
            if (!t.names.empty()) s += ")";
            return s;
        }
        case K::RIntro: {
            std::string s = "rintro (";
            for (size_t i = 0; i < t.names.size(); ++i) {
                if (i) s += ", ";
                s += t.names[i];
            }
            return s + ")";
        }
        // Goal management
        case K::AllGoals: {
            std::string inner;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) inner += "; ";
                inner += formatTactic(t.subTactics[i]);
            }
            return "all_goals { " + inner + " }";
        }
        case K::AnyGoals: {
            std::string inner;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) inner += "; ";
                inner += formatTactic(t.subTactics[i]);
            }
            return "any_goals { " + inner + " }";
        }
        case K::Case: {
            std::string s = "case";
            for (auto& n : t.names) s += " " + n;
            s += " => {";
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                s += " " + formatTactic(t.subTactics[i]) + ";";
            }
            return s + " }";
        }
        case K::Done:        return "done";
        case K::Skip:        return "skip";
        // Numeric / cast
        case K::Zify:        return "zify";
        case K::PushCast:    return "push_cast";
        case K::PullCast:    return "pull_cast";
        case K::ModCast:     return "mod_cast";
        case K::LinearComb:
            return "linear_combination" +
                   (t.term ? " " + formatExpr(t.term.get()) : "");
        case K::FinCases:
            return "fin_cases" + (t.names.empty() ? "" : " " + t.names[0]);
        case K::IntervalCases:
            return "interval_cases" + (t.names.empty() ? "" : " " + t.names[0]);
        case K::NativeDecide: return "native_decide";
        case K::Reduce: {
            std::string s = "reduce";
            if (!t.names.empty()) {
                s += " [";
                for (size_t i = 0; i < t.names.size(); ++i) { if (i) s += ", "; s += t.names[i]; }
                s += "]";
            }
            return s;
        }
        case K::InferInstance:  return "infer_instance";
        case K::NormFin:        return "norm_fin";
        case K::BitBlast:       return "bitblast";
        case K::Trace:
            return "trace" + (t.names.empty() ? "" : " \"" + t.names[0] + "\"");
        case K::WithReducible: {
            std::string inner;
            for (size_t i = 0; i < t.subTactics.size(); ++i) {
                if (i) inner += "; ";
                inner += formatTactic(t.subTactics[i]);
            }
            return t.subTactics.size() == 1 && t.altTactics.empty()
                ? "with_reducible " + inner
                : "with_reducible { " + inner + " }";
        }
    }
    return "?";
}

std::string PrettyPrinter::formatTacticBlock(const std::vector<TacticNode>& tactics) {
    std::string s = "{\n";
    indent_++;
    for (auto& t : tactics) {
        s += std::string(indent_ * 4, ' ');
        s += formatTactic(t) + ";\n";
    }
    indent_--;
    s += std::string(indent_ * 4, ' ') + "}";
    return s;
}

// ── Statement formatting ─────────────────────────────────────────────────────

std::string PrettyPrinter::formatStmt(const Stmt* s, int) {
    if (!s) return ";";
    const std::string nt = s->getNodeType();

    if (nt == "ReturnStmt") {
        auto* r = static_cast<const ReturnStmt*>(s);
        return "return " + (r->getValue() ? formatExpr(r->getValue()) : "") + ";";
    }
    if (nt == "VariableDecl") {
        auto* v = static_cast<const VariableDecl*>(s);
        std::string kw = (v->getMutability() == VariableDecl::Mutability::Mutable) ? "var " : "let ";
        std::string s2 = kw + v->getName();
        if (v->getType()) s2 += ": " + formatType(v->getType());
        if (v->getInitializer()) s2 += " = " + formatExpr(v->getInitializer());
        return s2 + ";";
    }
    if (nt == "ExprStmt") {
        return formatExpr(static_cast<const ExprStmt*>(s)->getExpr()) + ";";
    }
    if (nt == "AssignmentStmt") {
        auto* a = static_cast<const AssignmentStmt*>(s);
        return formatExpr(a->getTarget()) + " = " + formatExpr(a->getValue()) + ";";
    }
    if (nt == "IfStmt") {
        auto* is = static_cast<const IfStmt*>(s);
        std::string r = "if (" + formatExpr(is->getCondition()) + ") { " +
                        formatStmt(is->getThenBranch()) + " }";
        if (is->hasElse())
            r += " else { " + formatStmt(is->getElseBranch()) + " }";
        return r;
    }
    if (nt == "ForInStmt") {
        auto* f = static_cast<const ForInStmt*>(s);
        std::string r = "for " + f->getVariableName() + " in " +
                        formatExpr(f->getIterable()) + " {\n";
        indent_++;
        for (auto& st : f->getBody())
            r += std::string(indent_ * 4, ' ') + formatStmt(st.get()) + "\n";
        indent_--;
        r += std::string(indent_ * 4, ' ') + "}";
        return r;
    }
    if (nt == "LoopStmt") {
        auto* l = static_cast<const LoopStmt*>(s);
        std::string r = "loop {\n";
        indent_++;
        for (auto& st : l->getBody())
            r += std::string(indent_ * 4, ' ') + formatStmt(st.get()) + "\n";
        indent_--;
        r += std::string(indent_ * 4, ' ') + "}";
        return r;
    }
    if (nt == "BreakStmt") return "break;";
    if (nt == "DecreasingStmt") {
        auto* d = static_cast<const DecreasingStmt*>(s);
        return "decreasing(" + formatExpr(d->getMeasure()) + ");";
    }
    return "/* TODO: " + nt + " */;";
}

std::string PrettyPrinter::formatBody(const std::vector<std::unique_ptr<Stmt>>& body) {
    std::string s = "{\n";
    indent_++;
    for (auto& st : body)
        s += std::string(indent_ * 4, ' ') + formatStmt(st.get()) + "\n";
    indent_--;
    s += std::string(indent_ * 4, ' ') + "}";
    return s;
}

// ── Helpers ──────────────────────────────────────────────────────────────────

std::string PrettyPrinter::formatParam(const Parameter& p) {
    return p.getName() + ": " + formatType(p.getType());
}

std::string PrettyPrinter::formatGenericParams(
        const std::vector<GenericParam>& gps,
        const std::vector<FunctionDecl::ClassConstraint>& constraints) {
    std::string s;
    if (!gps.empty()) {
        s += "<";
        for (size_t i = 0; i < gps.size(); ++i) {
            if (i) s += ", ";
            s += gps[i].name;
        }
        s += ">";
    }
    if (!constraints.empty()) {
        s += "[";
        for (size_t i = 0; i < constraints.size(); ++i) {
            if (i) s += ", ";
            s += constraints[i].className;
            if (!constraints[i].typeArgs.empty()) {
                s += "<";
                for (size_t j = 0; j < constraints[i].typeArgs.size(); ++j) {
                    if (j) s += ", ";
                    s += constraints[i].typeArgs[j];
                }
                s += ">";
            }
        }
        s += "]";
    }
    return s;
}

// ── Declaration formatting ───────────────────────────────────────────────────

void PrettyPrinter::formatFunctionDecl(const FunctionDecl& decl) {
    // Attributes
    for (auto& attr : decl.getAttributes()) {
        emitIndent(); emit("@[" + attr + "]"); newline();
    }

    emitIndent();
    if (decl.isExported()) emit("export ");

    std::string keyword;
    if (decl.isAxiom())   keyword = "axiom";
    else if (decl.isTheorem()) keyword = "theorem";
    else                       keyword = "function";

    emit(keyword + " " + decl.getName());
    emit(formatGenericParams(decl.getGenericParams(), decl.getConstraints()));
    emit("(");
    for (size_t i = 0; i < decl.getParameters().size(); ++i) {
        if (i) emit(", ");
        emit(formatParam(*decl.getParameters()[i]));
    }
    emit(")");
    if (decl.getReturnType()) emit(" -> " + formatType(decl.getReturnType()));

    if (decl.isSignature()) {
        emit(";");
        newline();
        return;
    }

    // For theorems: check if body has exactly one TacticBlockExpr return
    if (decl.isTheorem() && !decl.getBody().empty()) {
        // Look for a return stmt with TacticBlockExpr
        const Stmt* lastStmt = decl.getBody().back().get();
        if (lastStmt && lastStmt->getNodeType() == "ReturnStmt") {
            auto* rs = static_cast<const ReturnStmt*>(lastStmt);
            if (rs->getValue() && rs->getValue()->getNodeType() == "TacticBlockExpr") {
                auto* tb = static_cast<const TacticBlockExpr*>(rs->getValue());
                emit(" by " + formatTacticBlock(tb->getTactics()));
                newline();
                return;
            }
        }
    }

    emit(" ");
    emit(formatBody(decl.getBody()));
    newline();
}

void PrettyPrinter::formatTypeDecl(const TypeDecl& decl) {
    emitIndent();
    if (decl.isExported()) emit("export ");
    emit("type " + decl.getTypeName());
    if (!decl.getTypeParams().empty()) {
        emit("<");
        for (size_t i = 0; i < decl.getTypeParams().size(); ++i) {
            if (i) emit(", ");
            emit(decl.getTypeParams()[i]);
        }
        emit(">");
    }
    if (decl.getType()) emit(" = " + formatType(decl.getType()));
    emit(";");
    newline();
}

void PrettyPrinter::formatClassDecl(const ClassDecl& decl) {
    emitIndent();
    if (decl.isExported()) emit("export ");
    emit("class " + decl.getName());
    if (!decl.getTypeParams().empty()) {
        emit("<");
        for (size_t i = 0; i < decl.getTypeParams().size(); ++i) {
            if (i) emit(", ");
            emit(decl.getTypeParams()[i]);
        }
        emit(">");
    }
    emit(" {\n");
    indent_++;
    for (auto& m : decl.getMethods()) {
        if (!m) continue;
        formatFunctionDecl(*m);
    }
    indent_--;
    emitIndent(); emit("}"); newline();
}

void PrettyPrinter::formatInstanceDecl(const InstanceDecl& decl) {
    emitIndent();
    if (decl.isExported()) emit("export ");
    emit("instance " + decl.getClassName());
    if (!decl.getTypeArgs().empty()) {
        emit("<");
        for (size_t i = 0; i < decl.getTypeArgs().size(); ++i) {
            if (i) emit(", ");
            emit(formatType(decl.getTypeArgs()[i].get()));
        }
        emit(">");
    }
    emit(" {\n");
    indent_++;
    for (auto& m : decl.getMethods()) {
        if (!m) continue;
        formatFunctionDecl(*m);
    }
    indent_--;
    emitIndent(); emit("}"); newline();
}

void PrettyPrinter::formatTacticDeclNode(const TacticDecl& decl) {
    emitIndent();
    if (decl.isExported()) emit("export ");
    emit("tactic " + decl.getName() + " ");
    emit(formatTacticBlock(decl.getBody()));
    newline();
}

// ── Top-level program ────────────────────────────────────────────────────────

void PrettyPrinter::formatProgram(const Program& program) {
    bool first = true;

    // Module declaration
    if (!program.getModuleName().empty()) {
        emit("module " + program.getModuleName() + ";");
        newline(); blankLine();
        first = false;
    }

    // Imports
    for (auto& imp : program.getImports()) {
        switch (imp->getKind()) {
            case ImportDecl::ImportKind::Default:
                emit("import \"" + imp->getModuleName() + "\";");
                break;
            case ImportDecl::ImportKind::All:
                emit("import * \"" + imp->getModuleName() + "\";");
                break;
            case ImportDecl::ImportKind::Specific: {
                emit("import { ");
                auto& syms = imp->getSymbols();
                for (size_t i = 0; i < syms.size(); ++i) {
                    if (i) emit(", ");
                    emit(syms[i]);
                }
                emit(" } \"" + imp->getModuleName() + "\";");
                break;
            }
        }
        newline();
        first = false;
    }
    if (!program.getImports().empty()) blankLine();

    // Type declarations
    for (auto& td : program.getTypeDecls()) {
        if (!first) blankLine();
        formatTypeDecl(*td);
        first = false;
    }

    // Class declarations
    for (auto& cd : program.getClasses()) {
        if (!first) blankLine();
        formatClassDecl(*cd);
        first = false;
    }

    // Instance declarations
    for (auto& id : program.getInstances()) {
        if (!first) blankLine();
        formatInstanceDecl(*id);
        first = false;
    }

    // Tactic declarations
    for (auto& tac : program.getTacticDecls()) {
        if (!first) blankLine();
        formatTacticDeclNode(*tac);
        first = false;
    }

    // Functions and interactions (interleaved in original order is not possible
    // since Program stores them in separate vectors; emit functions then interactions)
    for (auto& fn : program.getFunctions()) {
        if (!first) blankLine();
        formatFunctionDecl(*fn);
        first = false;
    }
    for (auto& ia : program.getInteractions()) {
        if (!first) blankLine();
        emitIndent();
        if (ia->isExported()) emit("export ");
        emit("interaction " + ia->getName());
        emit(formatGenericParams(ia->getGenericParams()));
        emit("(");
        for (size_t i = 0; i < ia->getParameters().size(); ++i) {
            if (i) emit(", ");
            emit(formatParam(*ia->getParameters()[i]));
        }
        emit(")");
        if (ia->getReturnType()) emit(" -> " + formatType(ia->getReturnType()));
        if (!ia->isSignature()) {
            emit(" ");
            emit(formatBody(ia->getBody()));
        } else {
            emit(";");
        }
        newline();
        first = false;
    }
}

std::string PrettyPrinter::format(const Program& program) {
    out_.clear();
    indent_ = 0;
    formatProgram(program);
    return out_;
}

} // namespace first
