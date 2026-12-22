#include "test_framework.h"
#include "first/compiler.h"
#include <iostream>

// Tests for theorem prover support for algebraic effects:
// Handler<E>, pureInteraction, simulate, and the simulate_pure axiom.

static bool typeCheck(const std::string& source, const std::string& label) {
    first::Compiler compiler;
    compiler.setTypeCheckOnly(true);
    return compiler.compileFromString(source, label);
}

void test_handler_type_valid() {
    std::string source = R"(
        effect IO {
            println(s: String) -> Unit;
            readLine() -> String;
        }
        theorem handler_param(h: Handler<IO>) -> Eq(1, 1) by {
            refl;
        }
        interaction<IO> main() -> Unit { println("hi"); }
    )";
    bool ok = typeCheck(source, "test_handler_type.first");
    ASSERT(ok, "Handler<E> should be accepted as a valid parameter type in theorems");
    std::cout << "✓ Handler<E> is a valid type annotation in theorems\n";
}

void test_simulate_pure_simp() {
    std::string source = R"(
        effect IO {
            println(s: String) -> Unit;
        }
        theorem simulate_pure(x: Int, h: Handler<IO>)
            -> Eq(simulate(pureInteraction(x), h), x) by {
            simp;
        }
        interaction<IO> main() -> Unit { println("hi"); }
    )";
    bool ok = typeCheck(source, "test_simulate_pure_simp.first");
    ASSERT(ok, "simulate(pureInteraction(x), h) = x should be provable by simp");
    std::cout << "✓ simulate_pure theorem provable by simp\n";
}

void test_simulate_deterministic_refl() {
    std::string source = R"(
        effect IO {
            println(s: String) -> Unit;
        }
        theorem simulate_deterministic(x: Int, h: Handler<IO>)
            -> Eq(simulate(pureInteraction(x), h), simulate(pureInteraction(x), h)) by {
            refl;
        }
        interaction<IO> main() -> Unit { println("hi"); }
    )";
    bool ok = typeCheck(source, "test_simulate_deterministic.first");
    ASSERT(ok, "Eq(simulate(...), simulate(...)) with same args should be provable by refl");
    std::cout << "✓ simulate deterministic theorem provable by refl\n";
}

void test_simulate_handler_independent() {
    std::string source = R"(
        effect IO {
            println(s: String) -> Unit;
        }
        theorem simulate_independent(x: Int, h1: Handler<IO>, h2: Handler<IO>)
            -> Eq(simulate(pureInteraction(x), h1), simulate(pureInteraction(x), h2)) by {
            simp;
        }
        interaction<IO> main() -> Unit { println("hi"); }
    )";
    bool ok = typeCheck(source, "test_simulate_independent.first");
    ASSERT(ok, "simulate(pureInteraction(x), h1) = simulate(pureInteraction(x), h2) provable by simp");
    std::cout << "✓ simulate handler-independence theorem provable by simp\n";
}

void test_simulate_pure_refl() {
    std::string source = R"(
        effect IO {
            println(s: String) -> Unit;
        }
        theorem simulate_pure_refl(x: Int, h: Handler<IO>)
            -> Eq(simulate(pureInteraction(x), h), x) by {
            refl;
        }
        interaction<IO> main() -> Unit { println("hi"); }
    )";
    bool ok = typeCheck(source, "test_simulate_pure_refl.first");
    ASSERT(ok, "simulate(pureInteraction(x), h) = x should also be provable by refl");
    std::cout << "✓ simulate_pure theorem provable by refl\n";
}

void test_multiple_effect_handler_types() {
    std::string source = R"(
        effect IO {
            println(s: String) -> Unit;
        }
        effect DB {
            query(sql: String) -> String;
        }
        theorem multi_handler(h1: Handler<IO>, h2: Handler<DB>, x: Int)
            -> Eq(simulate(pureInteraction(x), h1), x) by {
            simp;
        }
        interaction<IO, DB> main() -> Unit { println("hi"); }
    )";
    bool ok = typeCheck(source, "test_multi_handler_types.first");
    ASSERT(ok, "Handler<IO> and Handler<DB> should both be valid types in the same theorem");
    std::cout << "✓ multiple Handler<E> types in one theorem\n";
}

void test_effect_theorems_all() {
    std::cout << "=== Effect Theorem Prover Tests ===\n";
    test_handler_type_valid();
    test_simulate_pure_simp();
    test_simulate_deterministic_refl();
    test_simulate_handler_independent();
    test_simulate_pure_refl();
    test_multiple_effect_handler_types();
}
