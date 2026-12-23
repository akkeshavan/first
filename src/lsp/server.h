#pragma once

#include "first/compiler.h"
#include "first/error_reporter.h"
#include <nlohmann/json.hpp>
#include <map>
#include <memory>
#include <string>
#include <unordered_map>
#include <vector>

namespace first {
namespace lsp {

using json = nlohmann::json;

class FirstLspServer {
public:
    FirstLspServer();
    void run();

private:
    // ── document store ───────────────────────────────────────────────────────
    struct DocumentState {
        std::string content;
        std::unique_ptr<Compiler> compiler; // last compile result
    };
    std::unordered_map<std::string, DocumentState> documents_;

    // ── symbol index ─────────────────────────────────────────────────────────
    struct SymbolEntry {
        std::string name;
        std::string signature;
        int kind; // LSP CompletionItemKind (3=Function, 7=Class/Type, 14=Keyword)
    };
    // key: lowercase module name → symbols declared in that module
    std::unordered_map<std::string, std::vector<SymbolEntry>> symbolIndex_;
    // Prelude symbols — always injected regardless of import statements
    std::vector<SymbolEntry> alwaysAvailable_;

    // ── server state ─────────────────────────────────────────────────────────
    bool initialized_   = false;
    bool shuttingDown_  = false;
    std::string workspaceRoot_;  // first workspace folder
    std::string libPath_;        // path to lib/ stdlib directory

    // ── I/O ──────────────────────────────────────────────────────────────────
    json  readMessage();
    void  writeMessage(const json& msg);
    void  sendResponse(const json& id, const json& result);
    void  sendError(const json& id, int code, const std::string& message);
    void  sendNotification(const std::string& method, const json& params);
    void  logInfo(const std::string& msg);

    // ── dispatch ─────────────────────────────────────────────────────────────
    void processMessage(const json& msg);

    // ── request handlers (return result JSON) ────────────────────────────────
    json handleInitialize(const json& params);
    json handleHover(const json& params);
    json handleCompletion(const json& params);
    json handleDefinition(const json& params);

    // ── notification handlers (no response) ──────────────────────────────────
    void handleInitialized(const json& params);
    void handleDidOpen(const json& params);
    void handleDidChange(const json& params);
    void handleDidSave(const json& params);
    void handleDidClose(const json& params);
    void handleSetTrace(const json& params);

    // ── helpers ──────────────────────────────────────────────────────────────
    void compileAndPublishDiagnostics(const std::string& uri, const std::string& content);
    std::string uriToPath(const std::string& uri) const;
    std::string findWordAt(const std::string& content, int line, int character) const;

    // ── symbol index helpers ──────────────────────────────────────────────────
    void buildSymbolIndex();
    void indexFile(const std::string& path, const std::string& moduleKey, bool always);
    std::vector<std::string> parseImports(const std::string& content) const;
    static std::string moduleLower(const std::string& name);

    static const std::vector<std::string>& keywords();
    static json makeDiagnostic(const CompilerError& err, const std::string& uri);
    static json makeRange(size_t startLine, size_t startCol,
                          size_t endLine,   size_t endCol);
};

} // namespace lsp
} // namespace first
