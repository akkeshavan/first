#include "first/proof/proof_term.h"

namespace first {
namespace proof {

std::unique_ptr<ProofTerm> ProofTerm::fvar(std::string name) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::FVar;
    t->name = std::move(name);
    return t;
}

std::unique_ptr<ProofTerm> ProofTerm::bvar(int idx) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::BVar;
    t->idx = idx;
    return t;
}

std::unique_ptr<ProofTerm> ProofTerm::constant(std::string name) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::Const;
    t->name = std::move(name);
    return t;
}

std::unique_ptr<ProofTerm> ProofTerm::app(std::unique_ptr<ProofTerm> fn,
                                            std::unique_ptr<ProofTerm> arg) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::App;
    t->children.push_back(std::move(fn));
    t->children.push_back(std::move(arg));
    return t;
}

std::unique_ptr<ProofTerm> ProofTerm::lam(std::string binder,
                                            std::unique_ptr<ProofTerm> body) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::Lam;
    t->name = std::move(binder);
    t->children.push_back(std::move(body));
    return t;
}

std::unique_ptr<ProofTerm> ProofTerm::let_(std::string binder,
                                             std::unique_ptr<ProofTerm> val,
                                             std::unique_ptr<ProofTerm> body,
                                             std::shared_ptr<ast::Type> typeAnnotation) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::Let;
    t->name = std::move(binder);
    t->typeAnnotation = std::move(typeAnnotation);
    t->children.push_back(std::move(val));
    t->children.push_back(std::move(body));
    return t;
}

std::unique_ptr<ProofTerm> ProofTerm::hole(std::string desc) {
    auto t = std::make_unique<ProofTerm>();
    t->kind = Kind::Hole;
    t->holeDesc = std::move(desc);
    return t;
}

bool ProofTerm::isComplete() const {
    if (kind == Kind::Hole) return false;
    for (const auto& c : children)
        if (c && !c->isComplete()) return false;
    return true;
}

std::string ProofTerm::display() const {
    switch (kind) {
        case Kind::FVar:  return name;
        case Kind::BVar:  return "#" + std::to_string(idx);
        case Kind::Const: return name;
        case Kind::Hole:  return "?(" + holeDesc + ")";
        case Kind::App: {
            if (children.size() < 2) return "?app";
            return "(" + children[0]->display() + " " + children[1]->display() + ")";
        }
        case Kind::Lam: {
            if (children.empty()) return "?lam";
            return "(fun " + name + " => " + children[0]->display() + ")";
        }
        case Kind::Pi: {
            if (children.size() < 2) return "?pi";
            return "(Pi " + name + " : " + children[0]->display() + ", " + children[1]->display() + ")";
        }
        case Kind::Let: {
            if (children.size() < 2) return "?let";
            return "(let " + name + " := " + children[0]->display() + " in " + children[1]->display() + ")";
        }
    }
    return "?unknown";
}

std::unique_ptr<ProofTerm> ProofTerm::clone() const {
    auto t = std::make_unique<ProofTerm>();
    t->kind = kind;
    t->name = name;
    t->idx = idx;
    t->holeDesc = holeDesc;
    t->typeAnnotation = typeAnnotation;  // shared_ptr copy: both share ownership
    for (const auto& c : children)
        t->children.push_back(c ? c->clone() : nullptr);
    return t;
}

} // namespace proof
} // namespace first
