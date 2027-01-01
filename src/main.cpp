#include <iostream>
#include <fstream>
#include <string>
#include <filesystem>
#include <cstdlib>
#include <chrono>
#include <llvm/Support/InitLLVM.h>
#include "first/compiler.h"
#include "first/error_reporter.h"
#include "first/format/pretty_printer.h"
#include "first/ai_error_enhancer.h"

#if defined(__linux__)
#include <unistd.h>
#elif defined(__APPLE__)
#include <mach-o/dyld.h>
#elif defined(_WIN32)
#include <windows.h>
#endif

namespace {

// Resolve path to the running executable so we can compute PREFIX/lib/first for stdlib.
std::string getExecutablePath(const char* argv0) {
#if defined(__linux__)
    char buf[4096];
    ssize_t n = readlink("/proc/self/exe", buf, sizeof(buf) - 1);
    if (n > 0) {
        buf[n] = '\0';
        return std::string(buf);
    }
    return "";
#elif defined(__APPLE__)
    char buf[1024];
    uint32_t size = sizeof(buf);
    if (_NSGetExecutablePath(buf, &size) == 0) return std::string(buf);
    return "";
#elif defined(_WIN32)
    char buf[MAX_PATH];
    if (GetModuleFileNameA(nullptr, buf, MAX_PATH)) return std::string(buf);
    return "";
#else
    (void)argv0;
    return "";
#endif
}

// Given executable path (e.g. /usr/local/bin/firstc), return PREFIX/lib/first (e.g. /usr/local/lib/first).
std::string getInstallLibDir(const std::string& executablePath) {
    if (executablePath.empty()) return "";
    std::filesystem::path exe(executablePath);
    std::filesystem::path prefix = exe.parent_path().parent_path();
    return (prefix / "lib" / "first").string();
}

}  // namespace

void printUsage(const char* programName) {
    std::cout << "First Programming Language Compiler\n";
    std::cout << "Usage: " << programName << " [options] <source_file>\n";
    std::cout << "\nOptions:\n";
    std::cout << "  -o <file>        Output file: .o = object only; .ll = LLVM IR; else executable (object + link)\n";
    std::cout << "  --eval <code>    Compile and run a snippet (wraps code in interaction main)\n";
    std::cout << "  --check <decl>   Type-check a theorem/function declaration without running it\n";
    std::cout << "  --version, -v    Print version information\n";
    std::cout << "  --help, -h       Print this help message\n";
    std::cout << "  --lib-path <dir>  Add a library search path (repeatable)\n";
    std::cout << "  --link-lib <lib>  Add -l<lib> to the linker command (repeatable)\n";
    std::cout << "  --link-obj <path> Add an extra .o file to the link step (repeatable)\n";
    std::cout << "  --verbose        Enable verbose output\n";
    std::cout << "  --force-effects    Require an explicit effect row on every interaction declaration\n";
    std::cout << "  --strict-specs     Make unverified @[requires]/@[ensures] obligations a hard error\n";
    std::cout << "  --allow-var        Allow `var` in pure functions (opt-out of default purity enforcement)\n";
    std::cout << "  --format         Pretty-print source file to stdout (AST-based formatter)\n";
    std::cout << "  --ai-errors           Use an LLM to add friendly explanations to errors\n";
    std::cout << "  --ai-provider <name>  Select provider: anthropic (default), openai, deepseek, kimi\n";
    std::cout << "                        Auto-detects from env vars if not specified\n";
    std::cout << "  --ai-model <model>    Override the default model for the selected provider\n";
    std::cout << "  Required env vars: ANTHROPIC_API_KEY | OPENAI_API_KEY | DEEPSEEK_API_KEY | MOONSHOT_API_KEY\n";
    std::cout << "\n";
}

void printVersion() {
    std::cout << "firstc version 0.8.0\n";
    std::cout << "First Programming Language Compiler\n";
}

int main(int argc, char* argv[]) {
    // Handle --version and --help before InitLLVM to avoid LLVM/ANTLR init on Linux
    // where library initialization can segfault (static init order, aarch64).
    if (argc >= 2) {
        std::string arg = argv[1];
        if (arg == "--version" || arg == "-v") {
            printVersion();
            return 0;
        }
        if (arg == "--help" || arg == "-h") {
            printUsage(argv[0]);
            return 0;
        }
    }

    llvm::InitLLVM init(argc, argv);
    if (argc < 2) {
        printUsage(argv[0]);
        return 1;
    }

    std::string sourceFile;
    std::string outputFile;
    std::string evalCode;
    std::string checkCode;
    bool verbose = false;
    bool formatMode = false;
    bool aiErrors = false;
    bool forceEffects = false;
    bool allowVar = false;
    bool strictSpecs = false;
    std::string aiProvider;
    std::string aiModel;
    std::vector<std::string> libPaths;
    std::vector<std::string> linkLibs;
    std::vector<std::string> linkObjs;

    // Parse command line arguments
    for (int i = 1; i < argc; ++i) {
        std::string arg = argv[i];

        if (arg == "--help" || arg == "-h") {
            printUsage(argv[0]);
            return 0;
        } else if (arg == "--version" || arg == "-v") {
            printVersion();
            return 0;
        } else if (arg == "--verbose") {
            verbose = true;
        } else if (arg == "--force-effects") {
            forceEffects = true;
        } else if (arg == "--strict-specs") {
            strictSpecs = true;
        } else if (arg == "--allow-var") {
            allowVar = true;
        } else if (arg == "--ai-errors") {
            aiErrors = true;
        } else if (arg == "--ai-provider" && i + 1 < argc) {
            aiProvider = argv[++i];
            aiErrors = true;
        } else if (arg == "--ai-model" && i + 1 < argc) {
            aiModel = argv[++i];
            aiErrors = true;
        } else if (arg == "--format") {
            formatMode = true;
        } else if (arg == "--lib-path" && i + 1 < argc) {
            libPaths.push_back(argv[++i]);
        } else if (arg == "--link-lib" && i + 1 < argc) {
            linkLibs.push_back(argv[++i]);
        } else if (arg == "--link-obj" && i + 1 < argc) {
            linkObjs.push_back(argv[++i]);
        } else if (arg == "--eval" && i + 1 < argc) {
            evalCode = argv[++i];
        } else if (arg == "--check" && i + 1 < argc) {
            checkCode = argv[++i];
        } else if (arg == "-o" && i + 1 < argc) {
            outputFile = argv[++i];
        } else if (arg.size() > 2 && arg.compare(0, 2, "-o") == 0) {
            outputFile = arg.substr(2);
        } else if (arg[0] != '-') {
            sourceFile = arg;
        } else {
            std::cerr << "Unknown option: " << arg << "\n";
            printUsage(argv[0]);
            return 1;
        }
    }

    if (!evalCode.empty()) {
        // --eval: wrap the snippet in an interaction main and compile + run it.
        std::filesystem::path tmpDir = std::filesystem::temp_directory_path();
        // Use a time-based unique subdirectory to avoid collisions between concurrent invocations.
        auto now = std::chrono::system_clock::now().time_since_epoch().count();
        std::filesystem::path evalDir = tmpDir / ("firstc_eval_" + std::to_string(now));
        std::error_code ec;
        std::filesystem::create_directories(evalDir, ec);
        std::filesystem::path srcPath = evalDir / "eval.first";
        std::filesystem::path binPath = evalDir / "eval";

        {
            std::ofstream out(srcPath);
            out << "import \"Prelude\";\n\n";
            out << "interaction main() -> Unit {\n";
            out << "    " << evalCode << "\n";
            out << "}\n";
        }

        first::Compiler compiler;
        std::string exePath = getExecutablePath(argv[0]);
        if (!exePath.empty()) {
            std::string installLib = getInstallLibDir(exePath);
            if (!installLib.empty()) compiler.setInstallLibPath(installLib);
        }
        for (const auto& p : libPaths) compiler.addLibPath(p);

        bool ok = compiler.compileToIR(srcPath.string());
        if (ok && !compiler.getErrorReporter().hasErrors()) {
            std::string objPath = binPath.string() + ".o";
            ok = compiler.writeObjectToFile(objPath);
            if (ok) ok = compiler.linkToExecutable(objPath, binPath.string());
        }

        if (!ok || compiler.getErrorReporter().hasErrors()) {
            compiler.getErrorReporter().printErrors();
            std::filesystem::remove_all(evalDir);
            return 1;
        }

        int ret = std::system(binPath.c_str());
        std::filesystem::remove_all(evalDir);
        return (ret == 0) ? 0 : 1;
    }

    if (!checkCode.empty()) {
        // --check: type-check a declaration snippet without running it.
        std::filesystem::path tmpDir = std::filesystem::temp_directory_path();
        auto now = std::chrono::system_clock::now().time_since_epoch().count();
        std::filesystem::path checkDir = tmpDir / ("firstc_check_" + std::to_string(now));
        std::error_code ec;
        std::filesystem::create_directories(checkDir, ec);
        std::filesystem::path srcPath = checkDir / "check.first";

        {
            std::ofstream out(srcPath);
            out << "import \"Prelude\";\n\n";
            out << checkCode << "\n";
        }

        first::Compiler compiler;
        std::string exePath = getExecutablePath(argv[0]);
        if (!exePath.empty()) {
            std::string installLib = getInstallLibDir(exePath);
            if (!installLib.empty()) compiler.setInstallLibPath(installLib);
        }
        for (const auto& p : libPaths) compiler.addLibPath(p);

        bool ok = compiler.compileToIR(srcPath.string());
        std::filesystem::remove_all(checkDir);

        if (!ok || compiler.getErrorReporter().hasErrors()) {
            compiler.getErrorReporter().printErrors();
            return 1;
        }
        std::cout << "OK\n";
        return 0;
    }

    if (formatMode) {
        if (sourceFile.empty()) {
            std::cerr << "Error: --format requires a source file\n";
            return 1;
        }
        first::Compiler compiler;
        std::string exePath = getExecutablePath(argv[0]);
        if (!exePath.empty()) {
            std::string installLib = getInstallLibDir(exePath);
            if (!installLib.empty()) compiler.setInstallLibPath(installLib);
        }
        for (const auto& p : libPaths) compiler.addLibPath(p);
        compiler.setGenerateIR(false);
        bool ok = compiler.compile(sourceFile);
        if (!ok || compiler.getErrorReporter().hasErrors()) {
            compiler.getErrorReporter().printErrors();
            return 1;
        }
        first::ast::Program* prog = compiler.getAST();
        if (!prog) {
            std::cerr << "Error: failed to parse " << sourceFile << "\n";
            return 1;
        }
        first::PrettyPrinter pp;
        std::cout << pp.format(*prog);
        return 0;
    }

    if (sourceFile.empty()) {
        std::cerr << "Error: No source file specified\n";
        printUsage(argv[0]);
        return 1;
    }

    // Create compiler and set install lib path (PREFIX/lib/first) so stdlib is found when run from install.
    first::Compiler compiler;
    std::string exePath = getExecutablePath(argv[0]);
    if (!exePath.empty()) {
        std::string installLib = getInstallLibDir(exePath);
        if (!installLib.empty()) compiler.setInstallLibPath(installLib);
    }
    for (const auto& p : libPaths) compiler.addLibPath(p);
    for (const auto& l : linkLibs) compiler.addLinkLib(l);
    for (const auto& o : linkObjs) compiler.addLinkObj(o);
    compiler.setForceEffects(forceEffects);
    if (allowVar) compiler.setLenient(true);
    if (strictSpecs) compiler.setStrictSpecs(true);

    if (verbose) {
        std::cout << "Compiling: " << sourceFile << "\n";
    }

    bool success;
    if (!outputFile.empty()) {
        // Phase 7: generate IR, then object (and optionally link to executable) or emit .ll
        success = compiler.compileToIR(sourceFile);
        if (success && !compiler.getErrorReporter().hasErrors()) {
            bool emitLLVMIR = (outputFile.size() >= 3 &&
                outputFile.compare(outputFile.size() - 3, 3, ".ll") == 0);
            if (emitLLVMIR) {
                success = compiler.writeIRToFile(outputFile);
                if (success && verbose) {
                    std::cout << "Wrote LLVM IR: " << outputFile << "\n";
                }
            } else {
                bool isObjectOnly = (outputFile.size() >= 2 &&
                    outputFile.compare(outputFile.size() - 2, 2, ".o") == 0);
                std::string objectPath;
                if (isObjectOnly) {
                    objectPath = outputFile;
                } else {
                    objectPath = outputFile + ".o";
                }
                success = compiler.writeObjectToFile(objectPath);
                if (success && !isObjectOnly) {
                    success = compiler.linkToExecutable(objectPath, outputFile);
                    if (success && verbose) {
                        std::cout << "Linked: " << outputFile << "\n";
                    }
                }
            }
        }
    } else {
        success = compiler.compile(sourceFile);
    }

    if (success && !compiler.getErrorReporter().hasErrors()) {
        // Print warnings even on success
        compiler.getErrorReporter().printErrors();
        if (verbose) {
            std::cout << "Compilation successful!\n";
        }
        return 0;
    } else {
        if (aiErrors) {
            first::AIErrorEnhancer enhancer;
            if (!aiProvider.empty() && !enhancer.setProvider(aiProvider)) {
                std::cerr << "note: unknown --ai-provider '" << aiProvider
                          << "' (valid: anthropic, openai, deepseek, kimi)\n";
            }
            if (!aiModel.empty()) enhancer.setModel(aiModel);
            if (enhancer.isAvailable()) {
                if (verbose)
                    std::cerr << "note: AI error explanations via " << enhancer.providerName() << "\n";
                enhancer.enhance(compiler.getErrorReporter());
            } else {
                std::cerr << "note: --ai-errors: no API key found";
                if (!aiProvider.empty())
                    std::cerr << " for provider '" << aiProvider << "'";
                std::cerr << " (set ANTHROPIC_API_KEY, OPENAI_API_KEY, DEEPSEEK_API_KEY, or MOONSHOT_API_KEY)\n";
            }
        }
        compiler.getErrorReporter().printErrors();
        return 1;
    }
}
