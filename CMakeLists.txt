cmake_minimum_required(VERSION 3.20)
project(FirstCompiler VERSION 0.8.1 LANGUAGES C CXX)

set(CMAKE_CXX_STANDARD 17)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

# Build options (must be before add_subdirectory(runtime) so runtime tests respect BUILD_TESTS)
option(BUILD_TESTS "Build test suite" ON)
option(BUILD_EXAMPLES "Build example programs" ON)

# Add runtime subdirectory
add_subdirectory(runtime)

# Output directories
set(CMAKE_RUNTIME_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/bin)
set(CMAKE_LIBRARY_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib)
set(CMAKE_ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_BINARY_DIR}/lib)

# Include directories
include_directories(${CMAKE_SOURCE_DIR}/include)
include_directories(${CMAKE_BINARY_DIR}/generated)

# nlohmann/json — used by first-lsp
# Prefer system package, then FetchContent, finally fall back to vendored header.
find_package(nlohmann_json QUIET)
if(NOT nlohmann_json_FOUND)
    if(EXISTS "${CMAKE_SOURCE_DIR}/vendor/nlohmann/json.hpp")
        # Vendored single-header — no network required.
        add_library(nlohmann_json::nlohmann_json INTERFACE IMPORTED GLOBAL)
        target_include_directories(nlohmann_json::nlohmann_json INTERFACE
            "${CMAKE_SOURCE_DIR}/vendor")
        set(nlohmann_json_FOUND TRUE)
    else()
        include(FetchContent)
        FetchContent_Declare(
            nlohmann_json
            GIT_REPOSITORY https://github.com/nlohmann/json.git
            GIT_TAG v3.11.3
            GIT_SHALLOW TRUE
        )
        FetchContent_MakeAvailable(nlohmann_json)
    endif()
endif()

# Find required packages
# Hint for LLVM when not set (e.g. manual builds on macOS).
# When installed via the Homebrew formula, LLVM_DIR is passed explicitly via -DLLVM_DIR.
# Probe unversioned first, then versioned (newest to oldest).
if(NOT LLVM_DIR)
  foreach(_llvm_candidate
      "/opt/homebrew/opt/llvm/lib/cmake/llvm"
      "/opt/homebrew/opt/llvm@22/lib/cmake/llvm"
      "/opt/homebrew/opt/llvm@21/lib/cmake/llvm"
      "/opt/homebrew/opt/llvm@20/lib/cmake/llvm"
      "/opt/homebrew/opt/llvm@19/lib/cmake/llvm"
      "/opt/homebrew/opt/llvm@18/lib/cmake/llvm"
      "/opt/homebrew/opt/llvm@17/lib/cmake/llvm"
      "/usr/local/opt/llvm/lib/cmake/llvm"
      "/usr/local/opt/llvm@22/lib/cmake/llvm"
      "/usr/local/opt/llvm@17/lib/cmake/llvm"
  )
    if(EXISTS "${_llvm_candidate}/LLVMConfig.cmake")
      set(LLVM_DIR "${_llvm_candidate}")
      break()
    endif()
  endforeach()
endif()
find_package(LLVM REQUIRED CONFIG)

# Z3 SMT solver (optional) — used for static refinement predicate discharge.
find_path(Z3_INCLUDE_DIR
    NAMES z3.h
    PATHS /opt/homebrew/include /usr/local/include /usr/include
)
find_library(Z3_LIBRARY
    NAMES z3
    PATHS /opt/homebrew/lib /usr/local/lib /usr/lib
)

# ANTLR4 runtime: use manual find_path/find_library (Ubuntu libantlr4-runtime-dev
# does not provide a CMake config; Homebrew and pkg-config paths work below)

# LLVM configuration
llvm_map_components_to_libnames(llvm_libs
    core
    support
    irreader
    bitreader
    bitwriter
    asmparser
    executionengine
    orcjit
    native
    target
    Passes
    ipo
    X86
    AArch64
)

# ANTLR4 grammar generation
set(ANTLR4_GENERATED_DIR ${CMAKE_BINARY_DIR}/generated)
file(MAKE_DIRECTORY ${ANTLR4_GENERATED_DIR})

# Find ANTLR4 tool (antlr4 from pip/antlr4-tools, or antlr from Homebrew)
find_program(ANTLR4_TOOL NAMES antlr4 antlr)
if(NOT ANTLR4_TOOL)
    message(WARNING "antlr4/antlr tool not found. Please install ANTLR4.")
    message(STATUS "  pip: pip install antlr4-tools")
    message(STATUS "  Homebrew: brew install antlr")
endif()

# Generate parser from grammar
set(GRAMMAR_FILE ${CMAKE_SOURCE_DIR}/docs/First.g4)
set(GENERATED_FILES
    ${ANTLR4_GENERATED_DIR}/FirstLexer.cpp
    ${ANTLR4_GENERATED_DIR}/FirstParser.cpp
    ${ANTLR4_GENERATED_DIR}/FirstLexer.h
    ${ANTLR4_GENERATED_DIR}/FirstParser.h
    ${ANTLR4_GENERATED_DIR}/FirstBaseListener.h
    ${ANTLR4_GENERATED_DIR}/FirstBaseListener.cpp
    ${ANTLR4_GENERATED_DIR}/FirstListener.h
    ${ANTLR4_GENERATED_DIR}/FirstListener.cpp
)

# antlr4-tools (pip) respects ANTLR4_TOOLS_ANTLR_VERSION; antlr (Homebrew) ignores it.
# Use 4.9.3 to match Ubuntu libantlr4-runtime-dev; Homebrew runtime is newer and backward compatible.
add_custom_command(
    OUTPUT ${GENERATED_FILES}
    COMMAND ${CMAKE_COMMAND} -E env ANTLR4_TOOLS_ANTLR_VERSION=4.9.3
        ${ANTLR4_TOOL} -Dlanguage=Cpp -visitor -listener -o ${ANTLR4_GENERATED_DIR} -package first ${GRAMMAR_FILE}
    DEPENDS ${GRAMMAR_FILE}
    COMMENT "Generating ANTLR4 parser from First.g4"
)

# Find ANTLR4 runtime include directory
find_path(ANTLR4_INCLUDE_DIR
    NAMES antlr4-runtime.h
    PATHS
        /opt/homebrew/include/antlr4-runtime
        /usr/local/include/antlr4-runtime
        /usr/include/antlr4-runtime
)

if(NOT ANTLR4_INCLUDE_DIR)
    # Try to find via pkg-config
    find_package(PkgConfig)
    if(PkgConfig_FOUND)
        pkg_check_modules(ANTLR4 antlr4-runtime)
        if(ANTLR4_FOUND)
            set(ANTLR4_INCLUDE_DIR ${ANTLR4_INCLUDE_DIRS})
        endif()
    endif()
endif()

# Find ANTLR4 library
find_library(ANTLR4_LIBRARY
    NAMES antlr4-runtime
    PATHS
        /opt/homebrew/lib
        /usr/local/lib
        /usr/lib
        /usr/lib/x86_64-linux-gnu
        /usr/lib/aarch64-linux-gnu
)

if(ANTLR4_INCLUDE_DIR AND ANTLR4_LIBRARY)
    message(STATUS "Found ANTLR4 include dir: ${ANTLR4_INCLUDE_DIR}")
    message(STATUS "Found ANTLR4 library: ${ANTLR4_LIBRARY}")
else()
    message(FATAL_ERROR "ANTLR4 runtime not found. Please install antlr4-cpp-runtime")
endif()

# antlrcpp::downCast was added in ANTLR4 C++ runtime 4.9.3.
# Ubuntu 22.04 ships libantlr4-runtime-dev 4.9.2 which is missing it.
# Detect and generate a compatibility shim so generated code compiles on both.
include(CheckCXXSourceCompiles)
set(CMAKE_REQUIRED_INCLUDES "${ANTLR4_INCLUDE_DIR}")
check_cxx_source_compiles("
#include <antlr4-runtime.h>
int main() { antlrcpp::downCast<antlr4::RuleContext*>((antlr4::RuleContext*)nullptr); return 0; }
" ANTLR4_HAS_DOWNCAST)
if(NOT ANTLR4_HAS_DOWNCAST)
    set(_compat_hdr "${CMAKE_BINARY_DIR}/antlrcpp_compat.h")
    file(WRITE "${_compat_hdr}"
"#pragma once
// Compatibility shim: antlrcpp::downCast added in ANTLR4 4.9.3 C++ runtime.
// Ubuntu 22.04 ships libantlr4-runtime-dev 4.9.2 which is missing it.
#ifndef ANTLRCPP_DOWNCAST_COMPAT
#define ANTLRCPP_DOWNCAST_COMPAT
namespace antlrcpp {
template<typename T, typename S> T downCast(S* p) { return dynamic_cast<T>(p); }
}
#endif
")
    message(STATUS "antlrcpp::downCast not found in runtime — injecting compat shim")
endif()

# Generated lexer/parser library (ANTLR used only for lexing in the current
# compiler pipeline; the hand-written parser lives in src/parser/parser.cpp).
add_library(first_parser STATIC
    ${GENERATED_FILES}
)
target_link_libraries(first_parser
    ${ANTLR4_LIBRARY}
)
target_include_directories(first_parser PUBLIC
    ${ANTLR4_GENERATED_DIR}
    ${ANTLR4_INCLUDE_DIR}
)
# Force-include the shim before every generated file when needed
if(NOT ANTLR4_HAS_DOWNCAST)
    target_compile_options(first_parser PRIVATE
        "-include" "${CMAKE_BINARY_DIR}/antlrcpp_compat.h"
    )
endif()

# Z3 optional integration (resolved early so first_compiler_lib can use it)
if(Z3_INCLUDE_DIR AND Z3_LIBRARY)
    message(STATUS "Found Z3 include: ${Z3_INCLUDE_DIR}")
    message(STATUS "Found Z3 library: ${Z3_LIBRARY}")
    set(Z3_LINK_FLAG ${Z3_LIBRARY})
    set(Z3_HAS_FLAG TRUE)
else()
    message(STATUS "Z3 not found — refinement static discharge disabled (runtime checks still active)")
    set(Z3_LINK_FLAG "")
    set(Z3_HAS_FLAG FALSE)
endif()

# Shared compiler library (all pipeline code except main entry points)
set(COMPILER_LIB_SOURCES
    src/compiler.cpp
    src/error_reporter.cpp
    src/source_location.cpp
    src/parser/parser.cpp
    src/ast/types.cpp
    src/ast/validator.cpp
    src/ast/match_case.cpp
    src/ast/match_expr.cpp
    src/ast/lambda_expr.cpp
    src/ast/select_branch.cpp
    src/proof/proof_term.cpp
    src/proof/environment.cpp
    src/proof/checker.cpp
    src/semantic/symbol_table.cpp
    src/semantic/type_checker.cpp
    src/semantic/semantic_checker.cpp
    src/semantic/module_resolver.cpp
    src/semantic/derive_pass.cpp
    src/semantic/vc_generator.cpp
    src/ir/ir_generator.cpp
    src/format/pretty_printer.cpp
    src/macro/macro_expander.cpp
)
add_library(first_compiler_lib STATIC ${COMPILER_LIB_SOURCES})
target_include_directories(first_compiler_lib PUBLIC
    ${CMAKE_SOURCE_DIR}/include
    ${CMAKE_BINARY_DIR}/generated
    ${LLVM_INCLUDE_DIRS}
    ${ANTLR4_INCLUDE_DIR}
    ${ANTLR4_GENERATED_DIR}
)
target_compile_definitions(first_compiler_lib PUBLIC ${LLVM_DEFINITIONS})
if(Z3_HAS_FLAG)
    target_include_directories(first_compiler_lib PUBLIC ${Z3_INCLUDE_DIR})
    target_compile_definitions(first_compiler_lib PUBLIC FIRST_HAS_Z3)
endif()
if(FIRST_USE_GC)
    target_compile_definitions(first_compiler_lib PUBLIC FIRST_RUNTIME_USES_GC)
endif()
target_link_libraries(first_compiler_lib
    first_parser
    ${ANTLR4_LIBRARY}
    ${llvm_libs}
    ${Z3_LINK_FLAG}
)
if(NOT ANTLR4_HAS_DOWNCAST)
    target_compile_options(first_compiler_lib PRIVATE
        "-include" "${CMAKE_BINARY_DIR}/antlrcpp_compat.h"
    )
endif()

# firstc — CLI entry point; optionally links libcurl for --ai-errors
find_package(CURL QUIET)
add_executable(firstc src/main.cpp src/ai_error_enhancer.cpp)
target_link_libraries(firstc first_compiler_lib)
if(CURL_FOUND)
    target_include_directories(firstc PRIVATE ${CURL_INCLUDE_DIRS})
    target_link_libraries(firstc ${CURL_LIBRARIES})
    target_compile_definitions(firstc PRIVATE FIRST_HAS_CURL)
    message(STATUS "libcurl found — --ai-errors enabled")
else()
    message(STATUS "libcurl not found — --ai-errors will report unavailable at runtime")
endif()
add_dependencies(firstc first_runtime)

# first-lsp — LSP server, also links the shared compiler library
add_executable(first-lsp
    src/lsp/main.cpp
    src/lsp/server.cpp
)
target_link_libraries(first-lsp first_compiler_lib nlohmann_json::nlohmann_json)
install(TARGETS first-lsp DESTINATION bin COMPONENT first)

# fir package manager (stdlib only — no LLVM/ANTLR dependency)
add_executable(fir src/fir/main.cpp)
target_include_directories(fir PRIVATE ${CMAKE_SOURCE_DIR}/include)
set_target_properties(fir PROPERTIES CXX_STANDARD 17 CXX_STANDARD_REQUIRED ON)

# Test suite
if(BUILD_TESTS)
    enable_testing()
    add_subdirectory(tests)
endif()

# Examples
if(BUILD_EXAMPLES)
    add_subdirectory(examples)
endif()

# Installation (component "first" so productbuild .pkg has payload)
install(TARGETS firstc fir DESTINATION bin COMPONENT first)
# Stdlib (Prelude.first, etc.) next to binary scheme: PREFIX/lib/first/
install(DIRECTORY lib/ DESTINATION lib/first COMPONENT first)

# --- Packaging (installables for Apple and Linux, x86_64 and arm64) ---
set(CPACK_PACKAGE_NAME "first-compiler")
set(CPACK_PACKAGE_VERSION ${PROJECT_VERSION})
set(CPACK_PACKAGE_DESCRIPTION_SUMMARY "First programming language compiler and runtime")
set(CPACK_PACKAGE_VENDOR "First")
# Subdir under prefix for .pkg (empty = install directly to prefix)
set(CPACK_PACKAGE_INSTALL_DIRECTORY "")
if(APPLE)
    if(CMAKE_OSX_ARCHITECTURES)
        list(GET CMAKE_OSX_ARCHITECTURES 0 _cpack_arch)
    elseif(CMAKE_SYSTEM_PROCESSOR MATCHES "arm64|aarch64")
        set(_cpack_arch "arm64")
    else()
        set(_cpack_arch "x86_64")
    endif()
    set(CPACK_SYSTEM_NAME "Darwin-${_cpack_arch}")
else()
    if(CMAKE_SYSTEM_PROCESSOR MATCHES "aarch64|arm64|ARM64")
        set(_cpack_arch "aarch64")
    elseif(CMAKE_SYSTEM_PROCESSOR MATCHES "x86_64|amd64|AMD64")
        set(_cpack_arch "x86_64")
    else()
        set(_cpack_arch "${CMAKE_SYSTEM_PROCESSOR}")
    endif()
    set(CPACK_SYSTEM_NAME "${CMAKE_SYSTEM_NAME}-${_cpack_arch}")
endif()
set(CPACK_PACKAGE_FILE_NAME "${CPACK_PACKAGE_NAME}-${CPACK_PACKAGE_VERSION}-${CPACK_SYSTEM_NAME}")
# Put all installables in project dist/ folder
set(CPACK_OUTPUT_FILE_PREFIX "${CMAKE_SOURCE_DIR}/dist")
# Ensure dist/ exists when cpack runs: bake absolute path into generated script
set(_cpack_dist_abs "${CMAKE_SOURCE_DIR}/dist")
string(REPLACE "\\" "/" _cpack_dist_abs "${_cpack_dist_abs}")
set(_cpack_makedir "${CMAKE_BINARY_DIR}/cpack_makedir.cmake")
file(WRITE "${_cpack_makedir}" "file(MAKE_DIRECTORY \"${_cpack_dist_abs}\")\n")
set(CPACK_PRE_BUILD_SCRIPTS "${_cpack_makedir}")
set(CPACK_GENERATOR "TGZ;ZIP")
if(APPLE)
  list(APPEND CPACK_GENERATOR "productbuild")
  # .pkg installs to /usr/local (bin, lib, include) so firstc is on PATH when /usr/local/bin is
  set(CPACK_PACKAGING_INSTALL_PREFIX "/usr/local")
  set(CPACK_PRODUCTBUILD_IDENTIFIER "org.first.compiler")
  # Include install payload in .pkg (required for productbuild to show files)
  set(CPACK_COMPONENTS_ALL first)
  include(CPackComponent)
  cpack_add_component(first
    DISPLAY_NAME "First compiler and runtime"
    DESCRIPTION "firstc binary, libfirst_runtime.a, and runtime headers"
  )
endif()
if(UNIX AND NOT APPLE)
  list(APPEND CPACK_GENERATOR "DEB")
  set(CPACK_DEBIAN_PACKAGE_MAINTAINER "First Language <noreply@firstlang.dev>")
  set(CPACK_DEBIAN_PACKAGE_SECTION "devel")
  # libantlr4-runtime4.9: mandatory (parser); Ubuntu 22.04 + Debian 11/12.
  # libz3-4: needed for refinement type checking (Z3 SMT solver).
  # clang | g++: needed by firstc to link compiled First programs.
  # Note: Ubuntu 24.04 ships libantlr4-runtime4.10 (different soname) and
  # requires a separate build — it is not supported by this package.
  set(CPACK_DEBIAN_PACKAGE_DEPENDS
    "libc6 (>= 2.17), libstdc++6 (>= 9), libantlr4-runtime4.9, libz3-4, clang | g++")
endif()
include(CPack)

# Multi-module compilation support
# This allows compiling multiple First modules and linking them together
# Usage: firstc -o output.bc module1.first module2.first module3.first
# The compiler will automatically resolve imports and link modules
