#include "test_framework.h"
#include "first/compiler.h"
#include <iostream>

// Phase 1: algebraic effect rows — parsing and type-checking tests

static bool typeCheck(const std::string& source, const std::string& label) {
    first::Compiler compiler;
    compiler.setTypeCheckOnly(true);
    return compiler.compileFromString(source, label);
}

void test_effect_declaration() {
    std::string source = R"(
        effect IO {
            readLine() -> String;
            println(s: String) -> Unit;
        }
        interaction main() -> Unit {
        }
    )";
    bool ok = typeCheck(source, "test_effect_decl.first");
    ASSERT(ok, "effect declaration should parse and compile cleanly");
    std::cout << "✓ effect declaration parses and type-checks\n";
}

void test_effect_row_valid() {
    std::string source = R"(
        effect Log {
            logMsg(s: String) -> Unit;
        }
        interaction<Log> doLog() -> Unit {
            logMsg("hello");
        }
        interaction main() -> Unit {
        }
    )";
    bool ok = typeCheck(source, "test_effect_row_valid.first");
    ASSERT(ok, "calling an op that is in the declared effect row should succeed");
    std::cout << "✓ effect row: op in row compiles cleanly\n";
}

void test_effect_leak_caught() {
    std::string source = R"(
        effect IO {
            readIO() -> String;
        }
        effect DB {
            queryDB(sql: String) -> String;
        }
        interaction<IO> leaky() -> Unit {
            queryDB("SELECT 1");
        }
        interaction main() -> Unit {
        }
    )";
    bool ok = typeCheck(source, "test_effect_leak.first");
    ASSERT(!ok, "calling a DB op inside an IO-only interaction should fail");
    std::cout << "✓ effect leak correctly rejected by type checker\n";
}

void test_multiple_effects_in_row() {
    std::string source = R"(
        effect IO {
            readIO() -> String;
        }
        effect DB {
            queryDB(sql: String) -> String;
        }
        interaction<IO, DB> combined() -> Unit {
            readIO();
            queryDB("SELECT 1");
        }
        interaction main() -> Unit {
        }
    )";
    bool ok = typeCheck(source, "test_multi_effect_row.first");
    ASSERT(ok, "multiple effects in a row should all be allowed");
    std::cout << "✓ multiple effects in row: both ops allowed\n";
}

void test_bare_interaction_unrestricted() {
    std::string source = R"(
        effect IO {
            readIO2() -> String;
        }
        effect DB {
            queryDB2(sql: String) -> String;
        }
        interaction noRow() -> Unit {
            readIO2();
            queryDB2("x");
        }
        interaction main() -> Unit {
        }
    )";
    bool ok = typeCheck(source, "test_bare_interaction.first");
    ASSERT(ok, "bare interaction (no row) should be unrestricted");
    std::cout << "✓ bare interaction (no effect row) is unrestricted\n";
}

void test_effect_rows_all() {
    std::cout << "=== Effect Row Tests ===\n";
    test_effect_declaration();
    test_effect_row_valid();
    test_effect_leak_caught();
    test_multiple_effects_in_row();
    test_bare_interaction_unrestricted();
}
