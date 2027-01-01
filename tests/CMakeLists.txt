cmake_minimum_required(VERSION 3.20)

# Find testing framework (Catch2 or Google Test)
# For now, we'll use a simple test framework

add_executable(test_compiler
    test_main.cpp
    test_suite_runner.cpp
    test_error_reporter.cpp
    test_error_enhancements.cpp
    test_source_location.cpp
    test_lexer.cpp
    test_parser.cpp
    test_ast_basic.cpp
    test_ast_statements.cpp
    test_ast_functions.cpp
    test_ast_integration.cpp
    test_ast_validation.cpp
    test_symbol_table.cpp
    test_type_checker.cpp
    test_type_checker_composite.cpp
    test_type_checker_functions.cpp
    test_semantic_restrictions.cpp
    test_multimodule.cpp
    test_ir_generator.cpp
    test_ir_primitives.cpp
    test_ir_expressions.cpp
    test_ir_control_flow.cpp
    test_ir_functions.cpp
    test_ir_interactions.cpp
    test_ir_arrays.cpp
    test_ir_records.cpp
    test_ir_adts.cpp
    test_ir_closures.cpp
    test_ir_generics.cpp
    test_ir_effects.cpp
    test_effects_theorems.cpp
    test_integration.cpp
    test_compliance.cpp
)

# target_link_libraries moved below

# Add compiler source files to test executable
target_sources(test_compiler PRIVATE
    ${CMAKE_SOURCE_DIR}/src/compiler.cpp
    ${CMAKE_SOURCE_DIR}/src/error_reporter.cpp
    ${CMAKE_SOURCE_DIR}/src/source_location.cpp
    ${CMAKE_SOURCE_DIR}/src/parser/parser.cpp
    ${CMAKE_SOURCE_DIR}/src/ast/types.cpp
    ${CMAKE_SOURCE_DIR}/src/ast/validator.cpp
    ${CMAKE_SOURCE_DIR}/src/ast/match_case.cpp
    ${CMAKE_SOURCE_DIR}/src/ast/match_expr.cpp
    ${CMAKE_SOURCE_DIR}/src/ast/lambda_expr.cpp
    ${CMAKE_SOURCE_DIR}/src/ast/select_branch.cpp
    ${CMAKE_SOURCE_DIR}/src/proof/proof_term.cpp
    ${CMAKE_SOURCE_DIR}/src/proof/environment.cpp
    ${CMAKE_SOURCE_DIR}/src/proof/checker.cpp
    ${CMAKE_SOURCE_DIR}/src/semantic/symbol_table.cpp
    ${CMAKE_SOURCE_DIR}/src/semantic/derive_pass.cpp
    ${CMAKE_SOURCE_DIR}/src/semantic/type_checker.cpp
    ${CMAKE_SOURCE_DIR}/src/semantic/semantic_checker.cpp
    ${CMAKE_SOURCE_DIR}/src/semantic/module_resolver.cpp
    ${CMAKE_SOURCE_DIR}/src/semantic/vc_generator.cpp
    ${CMAKE_SOURCE_DIR}/src/ir/ir_generator.cpp
    ${CMAKE_SOURCE_DIR}/src/macro/macro_expander.cpp
    ${CMAKE_SOURCE_DIR}/src/format/pretty_printer.cpp
)

target_include_directories(test_compiler PRIVATE
    ${CMAKE_SOURCE_DIR}/include
    ${CMAKE_BINARY_DIR}/generated
    ${LLVM_INCLUDE_DIRS}
)

target_compile_definitions(test_compiler PRIVATE
    FIRST_TEST_SUITE_PATH="${CMAKE_SOURCE_DIR}/test-suite"
    ${LLVM_DEFINITIONS}
)

# Mirror Z3 integration from main CMakeLists so refinement tests run with Z3 discharge.
if(Z3_INCLUDE_DIR AND Z3_LIBRARY)
    target_include_directories(test_compiler PRIVATE ${Z3_INCLUDE_DIR})
    target_compile_definitions(test_compiler PRIVATE FIRST_HAS_Z3)
endif()

target_link_libraries(test_compiler
    first_parser
    ${ANTLR4_LIBRARY}
    ${llvm_libs}
    ${Z3_LINK_FLAG}
)

add_test(NAME CompilerTests COMMAND test_compiler)
