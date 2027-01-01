#pragma once

#include <map>
#include <string>
#include <utility>
#include <vector>
#include <memory>

namespace llvm {
    class Module;
    class LLVMContext;
}

namespace first {

class ErrorReporter;
class SourceLocation;

namespace ast {
    class Program;
}

class Compiler {
public:
    Compiler();
    ~Compiler();

    // Compile a source file
    bool compile(const std::string& sourceFile);

    // Compile a source file and generate/link LLVM IR (multi-module aware)
    bool compileToIR(const std::string& sourceFile);
    
    // Compile from source string (for testing)
    bool compileFromString(const std::string& source);
    
    // Compile from source string with a virtual filename (for better diagnostics)
    bool compileFromString(const std::string& source, const std::string& virtualFile);
    
    // Compile from source string without module resolution (for loading modules)
    // resolveModules: if false, skip module resolution to avoid recursion
    bool compileFromStringNoModules(const std::string& source, const std::string& virtualFile, bool resolveModules = true);

    // Set install lib directory (e.g. PREFIX/lib/first). When set, the compiler
    // looks here for stdlib modules (Prelude, etc.) so "firstc" works from any cwd after install.
    void setInstallLibPath(const std::string& path) { installLibPath_ = path; }

    // Add an extra library search path (e.g. a fir package directory).
    void addLibPath(const std::string& path) { extraLibPaths_.push_back(path); }
    const std::vector<std::string>& getExtraLibPaths() const { return extraLibPaths_; }

    // Add an extra -l<lib> flag forwarded to the system linker (e.g. "sqlite3").
    void addLinkLib(const std::string& lib) { extraLinkLibs_.push_back(lib); }

    // Add an extra .o file to include in the final link step (e.g. a compiled C wrapper).
    void addLinkObj(const std::string& obj) { extraLinkObjs_.push_back(obj); }

    // When true, compileFromString runs module resolution, typecheck, and semantic checks
    // (and IR generation). Used by the test suite to exercise typecheck without writing IR.
    void setGenerateIR(bool b) { generateIR_ = b; }

    // When true, runs all analysis passes (parse, type-check, semantic) but NOT IR/codegen.
    // Used by the LSP server to get full diagnostics without emitting LLVM IR.
    void setTypeCheckOnly(bool b) { typeCheckOnly_ = b; }

    // When true, bare `interaction` (no effect row) is a type error (--force-effects).
    void setForceEffects(bool b) { strictEffects_ = b; }
    void setRequireEffects(bool b) { strictEffects_ = b; } // backward-compat alias
    void setStrictEffects(bool b) { strictEffects_ = b; }  // backward-compat alias

    // When true, allow `var` in pure functions (opt-out of default purity enforcement).
    void setLenient(bool b) { lenient_ = b; }

    // When true, any unverified @[requires]/@[ensures] spec obligation (sorry-bodied __spec
    // theorem) is a hard compile error instead of a warning (--strict-specs).
    void setStrictSpecs(bool b) { strictSpecs_ = b; }

    // Position-keyed (1-based line, 1-based col) → hover type text.
    // Populated after a successful type-check pass (typeCheckOnly or generateIR mode).
    using HoverIndex = std::map<std::pair<size_t, size_t>, std::string>;
    const HoverIndex& getHoverIndex() const { return hoverIndex_; }

    // Get error reporter
    ErrorReporter& getErrorReporter() { return *errorReporter_; }
    
    // Get the AST (nullptr if compilation failed or AST not built yet)
    ast::Program* getAST() const { return ast_.get(); }
    
    // Get the generated IR module (nullptr if IR not generated yet)
    llvm::Module* getIRModule() const { return irModule_.get(); }
    
    // Write IR to file
    bool writeIRToFile(const std::string& filename) const;

    // Write object file from current IR module (Phase 7.1). Returns true on success.
    bool writeObjectToFile(const std::string& filename);

    // Link object file(s) with runtime to produce executable (Phase 7.2).
    // objectPath: path to .o file; outputPath: path to executable; runtimeLibPath: optional path to lib dir.
    bool linkToExecutable(const std::string& objectPath,
                          const std::string& outputPath,
                          const std::string& runtimeLibPath = "") const;
    
    // Link multiple IR modules together
    // Returns true on success, false on failure
    static bool linkModules(std::vector<std::unique_ptr<llvm::Module>> modules,
                            llvm::Module* destModule,
                            ErrorReporter& errorReporter);
    
    // Link with runtime library
    // Returns true on success, false on failure
    bool linkRuntimeLibrary(const std::string& runtimeLibPath = "");

private:
    std::string installLibPath_;
    std::vector<std::string> extraLibPaths_;
    std::vector<std::string> extraLinkLibs_;
    std::vector<std::string> extraLinkObjs_;
    std::unique_ptr<ErrorReporter> errorReporter_;
    std::unique_ptr<ast::Program> ast_;
    bool generateIR_;
    bool typeCheckOnly_ = false;
    bool strictEffects_ = false;
    bool lenient_ = false;
    bool strictSpecs_ = false;
    HoverIndex hoverIndex_;
    // Shared LLVM context for all modules produced/linked by this Compiler instance.
    // Must outlive any llvm::Module owned by this Compiler.
    std::unique_ptr<llvm::LLVMContext> irContext_;
    std::unique_ptr<llvm::Module> irModule_;
};

} // namespace first
