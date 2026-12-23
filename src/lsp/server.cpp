#include "server.h"
#include "first/ast/program.h"
#include "first/ast/declarations.h"
#include "first/semantic/type_checker.h"
#include <iostream>
#include <sstream>
#include <fstream>
#include <algorithm>
#include <cctype>
#include <cstring>

namespace first {
namespace lsp {

// ── helpers ──────────────────────────────────────────────────────────────────

static std::string trimUri(const std::string& uri) {
    // "file:///path/to/file.first" → "/path/to/file.first"
    if (uri.substr(0, 7) == "file://") {
        // file:///abs/path  or  file://host/path  — take everything after "file://"
        std::string path = uri.substr(7);
        if (!path.empty() && path[0] != '/') {
            // Windows drive letter: file:///C:/...
            auto slash = path.find('/');
            if (slash != std::string::npos) path = path.substr(slash);
        }
        return path;
    }
    return uri;
}

std::string FirstLspServer::uriToPath(const std::string& uri) const {
    return trimUri(uri);
}

// ── I/O ──────────────────────────────────────────────────────────────────────

json FirstLspServer::readMessage() {
    // LSP framing: "Content-Length: N\r\n\r\n{...json...}"
    std::string header;
    size_t contentLength = 0;
    while (true) {
        std::string line;
        if (!std::getline(std::cin, line)) return nullptr;
        // strip CR
        if (!line.empty() && line.back() == '\r') line.pop_back();
        if (line.empty()) break; // blank line = end of headers
        const std::string prefix = "Content-Length: ";
        if (line.substr(0, prefix.size()) == prefix)
            contentLength = std::stoul(line.substr(prefix.size()));
    }
    if (contentLength == 0) return nullptr;
    std::string body(contentLength, '\0');
    if (!std::cin.read(&body[0], contentLength)) return nullptr;
    try {
        return json::parse(body);
    } catch (...) {
        return nullptr;
    }
}

void FirstLspServer::writeMessage(const json& msg) {
    std::string body = msg.dump();
    std::string frame = "Content-Length: " + std::to_string(body.size()) + "\r\n\r\n" + body;
    std::cout << frame << std::flush;
}

void FirstLspServer::sendResponse(const json& id, const json& result) {
    writeMessage({{"jsonrpc","2.0"}, {"id",id}, {"result",result}});
}

void FirstLspServer::sendError(const json& id, int code, const std::string& message) {
    writeMessage({{"jsonrpc","2.0"}, {"id",id},
                  {"error", {{"code",code}, {"message",message}}}});
}

void FirstLspServer::sendNotification(const std::string& method, const json& params) {
    writeMessage({{"jsonrpc","2.0"}, {"method",method}, {"params",params}});
}

void FirstLspServer::logInfo(const std::string& msg) {
    // Log to stderr — LSP clients route this to the "Output" channel when
    // first.trace.server is enabled.
    std::cerr << "[first-lsp] " << msg << "\n";
}

// ── server loop ───────────────────────────────────────────────────────────────

FirstLspServer::FirstLspServer() = default;

void FirstLspServer::run() {
    logInfo("first-lsp started");
    while (!shuttingDown_) {
        json msg = readMessage();
        if (msg.is_null()) break;
        processMessage(msg);
    }
    logInfo("first-lsp stopped");
}

// ── dispatch ─────────────────────────────────────────────────────────────────

void FirstLspServer::processMessage(const json& msg) {
    bool isRequest = msg.contains("id");
    std::string method;
    if (msg.contains("method")) method = msg["method"].get<std::string>();
    json params = msg.contains("params") ? msg["params"] : json{};
    json id     = isRequest ? msg["id"] : json{};

    if (method == "shutdown") {
        shuttingDown_ = true;
        sendResponse(id, nullptr);
        return;
    }
    if (method == "exit") {
        std::exit(shuttingDown_ ? 0 : 1);
    }
    if (method == "initialize") {
        sendResponse(id, handleInitialize(params));
        return;
    }
    if (method == "initialized")               { handleInitialized(params); return; }
    if (method == "$/setTrace")                { handleSetTrace(params);    return; }
    if (method == "textDocument/didOpen")      { handleDidOpen(params);     return; }
    if (method == "textDocument/didChange")    { handleDidChange(params);   return; }
    if (method == "textDocument/didSave")      { handleDidSave(params);     return; }
    if (method == "textDocument/didClose")     { handleDidClose(params);    return; }

    // Requests that need a response
    if (isRequest) {
        if (method == "textDocument/hover")       { sendResponse(id, handleHover(params));      return; }
        if (method == "textDocument/completion")  { sendResponse(id, handleCompletion(params)); return; }
        if (method == "textDocument/definition")  { sendResponse(id, handleDefinition(params)); return; }
        // Unknown request → method not found
        sendError(id, -32601, "Method not found: " + method);
    }
}

// ── initialize ───────────────────────────────────────────────────────────────

json FirstLspServer::handleInitialize(const json& params) {
    initialized_ = true;

    // Grab workspace root so we can resolve imports
    if (params.contains("rootUri") && !params["rootUri"].is_null())
        workspaceRoot_ = uriToPath(params["rootUri"].get<std::string>());
    else if (params.contains("rootPath") && !params["rootPath"].is_null())
        workspaceRoot_ = params["rootPath"].get<std::string>();

    // Look for a sibling lib/ directory
    if (!workspaceRoot_.empty()) {
        std::string candidate = workspaceRoot_ + "/lib";
        std::ifstream probe(candidate + "/Prelude.first");
        if (probe.good()) libPath_ = candidate;
    }
    // Fall back to executable-adjacent lib/
    if (libPath_.empty()) {
        // Try known install location
        std::ifstream probe("/usr/local/lib/first/Prelude.first");
        if (probe.good()) libPath_ = "/usr/local/lib/first";
    }

    return {
        {"serverInfo", {{"name","first-lsp"}, {"version","0.1.0"}}},
        {"capabilities", {
            {"textDocumentSync", {
                {"openClose", true},
                {"change",    1},     // 1 = Full
                {"save",      {{"includeText", false}}}
            }},
            {"hoverProvider",      true},
            {"completionProvider", {
                {"triggerCharacters", {".", ":"}},
                {"resolveProvider",   false}
            }},
            {"definitionProvider", true}
        }}
    };
}

void FirstLspServer::handleInitialized(const json&) {}
void FirstLspServer::handleSetTrace(const json&) {}

// ── document lifecycle ────────────────────────────────────────────────────────

void FirstLspServer::handleDidOpen(const json& params) {
    auto uri     = params["textDocument"]["uri"].get<std::string>();
    auto content = params["textDocument"]["text"].get<std::string>();
    documents_[uri].content = content;
    compileAndPublishDiagnostics(uri, content);
}

void FirstLspServer::handleDidChange(const json& params) {
    auto uri = params["textDocument"]["uri"].get<std::string>();
    // Full-sync: take the last content change
    if (params.contains("contentChanges") && !params["contentChanges"].empty()) {
        auto content = params["contentChanges"].back()["text"].get<std::string>();
        documents_[uri].content = content;
        compileAndPublishDiagnostics(uri, content);
    }
}

void FirstLspServer::handleDidSave(const json& params) {
    auto uri = params["textDocument"]["uri"].get<std::string>();
    // Re-read from disk on save (may have been formatted externally)
    std::string path = uriToPath(uri);
    std::ifstream f(path);
    if (f.good()) {
        std::ostringstream ss;
        ss << f.rdbuf();
        documents_[uri].content = ss.str();
    }
    if (!documents_[uri].content.empty())
        compileAndPublishDiagnostics(uri, documents_[uri].content);
}

void FirstLspServer::handleDidClose(const json& params) {
    auto uri = params["textDocument"]["uri"].get<std::string>();
    documents_.erase(uri);
    // Clear diagnostics for the closed file
    sendNotification("textDocument/publishDiagnostics",
        {{"uri", uri}, {"diagnostics", json::array()}});
}

// ── compilation + diagnostics ─────────────────────────────────────────────────

json FirstLspServer::makeRange(size_t startLine, size_t startCol,
                                size_t endLine,   size_t endCol) {
    // LSP is 0-based; compiler is 1-based
    auto sl = startLine > 0 ? startLine - 1 : 0;
    auto sc = startCol  > 0 ? startCol  - 1 : 0;
    auto el = endLine   > 0 ? endLine   - 1 : 0;
    auto ec = endCol    > 0 ? endCol    - 1 : 0;
    return {
        {"start", {{"line", sl}, {"character", sc}}},
        {"end",   {{"line", el}, {"character", ec}}}
    };
}

json FirstLspServer::makeDiagnostic(const CompilerError& err, const std::string& /*uri*/) {
    int severity = (err.level == ErrorLevel::Error) ? 1 :
                   (err.level == ErrorLevel::Warning) ? 2 : 3;

    size_t line = err.location.getLine();
    size_t col  = err.location.getColumn();
    size_t endCol = col + (err.underlineLength > 0 ? err.underlineLength : 1);

    json d = {
        {"range",    makeRange(line, col, line, endCol)},
        {"severity", severity},
        {"source",   "first-lsp"},
        {"message",  err.message}
    };
    if (!err.errorCode.empty())
        d["code"] = err.errorCode.code;
    return d;
}

void FirstLspServer::compileAndPublishDiagnostics(const std::string& uri,
                                                   const std::string& content) {
    std::string path = uriToPath(uri);

    auto compiler = std::make_unique<Compiler>();
    compiler->setTypeCheckOnly(true);
    if (!libPath_.empty()) compiler->addLibPath(libPath_);

    // Also add the directory containing the file so sibling imports resolve
    auto lastSlash = path.rfind('/');
    if (lastSlash != std::string::npos)
        compiler->addLibPath(path.substr(0, lastSlash));

    compiler->compileFromString(content, path);

    // Build LSP diagnostic array from every error/warning
    json diags = json::array();
    for (const auto& e : compiler->getErrorReporter().getErrors())
        diags.push_back(makeDiagnostic(e, uri));

    documents_[uri].compiler = std::move(compiler);

    sendNotification("textDocument/publishDiagnostics",
        {{"uri", uri}, {"diagnostics", diags}});

    logInfo("compiled " + path + " → " + std::to_string(diags.size()) + " diagnostic(s)");
}

// ── hover ────────────────────────────────────────────────────────────────────

std::string FirstLspServer::findWordAt(const std::string& content,
                                        int line, int character) const {
    // Split into lines (0-based)
    std::vector<std::string> lines;
    std::istringstream ss(content);
    std::string l;
    while (std::getline(ss, l)) {
        if (!l.empty() && l.back() == '\r') l.pop_back();
        lines.push_back(l);
    }
    if (line < 0 || line >= (int)lines.size()) return {};
    const std::string& row = lines[line];
    if (character < 0 || character >= (int)row.size()) return {};

    int start = character;
    while (start > 0 && (std::isalnum(row[start-1]) || row[start-1] == '_')) --start;
    int end = character;
    while (end < (int)row.size() && (std::isalnum(row[end]) || row[end] == '_')) ++end;
    return row.substr(start, end - start);
}

json FirstLspServer::handleHover(const json& params) {
    auto uri  = params["textDocument"]["uri"].get<std::string>();
    int  line = params["position"]["line"].get<int>();      // 0-based
    int  col  = params["position"]["character"].get<int>(); // 0-based

    auto it = documents_.find(uri);
    if (it == documents_.end() || !it->second.compiler) return nullptr;

    const auto& hoverIdx = it->second.compiler->getHoverIndex();

    // Compiler uses 1-based, LSP sends 0-based → add 1
    size_t cLine = (size_t)line + 1;
    size_t cCol  = (size_t)col  + 1;

    // Exact match first
    auto hit = hoverIdx.find({cLine, cCol});
    if (hit == hoverIdx.end()) {
        // Scan nearby columns on the same line (identifiers start at first char)
        for (size_t dc = 0; dc < 20; ++dc) {
            if (cCol >= dc) {
                hit = hoverIdx.find({cLine, cCol - dc});
                if (hit != hoverIdx.end()) break;
            }
        }
    }

    std::string word = findWordAt(it->second.content, line, col);

    if (hit != hoverIdx.end() && !hit->second.empty()) {
        std::string text = word.empty()
            ? hit->second
            : word + " : " + hit->second;
        return {{"contents", {{"kind","markdown"},
                              {"value","```first\n" + text + "\n```"}}}};
    }

    // Fall back: search AST for a declaration with this name
    if (!word.empty() && it->second.compiler->getAST()) {
        const auto* prog = it->second.compiler->getAST();
        for (const auto& fn : prog->getFunctions()) {
            if (fn->getName() == word) {
                std::string sig = "function " + fn->getName() + "(";
                bool first = true;
                for (const auto& p : fn->getParameters()) {
                    if (!first) sig += ", ";
                    sig += p->getName() + ": " +
                           semantic::TypeChecker::typeToString(p->getType());
                    first = false;
                }
                sig += ") -> " + semantic::TypeChecker::typeToString(fn->getReturnType());
                return {{"contents", {{"kind","markdown"},
                                      {"value","```first\n" + sig + "\n```"}}}};
            }
        }
    }
    return nullptr;
}

// ── completion ───────────────────────────────────────────────────────────────

const std::vector<std::string>& FirstLspServer::keywords() {
    static const std::vector<std::string> kws = {
        "function", "interaction", "module", "import", "export",
        "theorem", "axiom", "tactic", "class", "instance", "type",
        "effect", "macro", "interface", "implementation",
        "let", "var", "return", "match", "if", "else", "for", "while",
        "loop", "break", "continue", "true", "false", "null",
        "by", "have", "calc", "exact", "ring", "omega", "simp",
        "linarith", "norm_num", "decide", "assumption", "rfl", "refl",
        "rw", "induction", "cases", "congr", "symm", "exfalso",
        "push_neg", "contrapose", "specialize", "obtain", "use",
        "try", "repeat", "first", "aesop", "positivity", "norm_cast",
        "field_simp", "tauto", "polyrith", "fun_prop", "gcongr", "fun",
        "in", "withHandler", "total", "Ok", "Err", "some", "none",
        "Int", "Float", "Bool", "String", "Char", "Unit",
        "Nat", "Prop", "Result", "Option", "Interaction", "Handler",
        "Refinement", "List", "Array", "Vec",
    };
    return kws;
}

json FirstLspServer::handleCompletion(const json& params) {
    auto uri = params["textDocument"]["uri"].get<std::string>();
    json items = json::array();

    // 1. Keywords and built-in types
    for (const auto& kw : keywords()) {
        items.push_back({
            {"label", kw},
            {"kind",  14},   // 14 = Keyword
            {"detail","keyword"}
        });
    }

    // 2. Names from the compiled AST
    auto it = documents_.find(uri);
    if (it != documents_.end() && it->second.compiler && it->second.compiler->getAST()) {
        const auto* prog = it->second.compiler->getAST();
        for (const auto& fn : prog->getFunctions()) {
            std::string sig = fn->getName() + "(";
            bool first = true;
            for (const auto& p : fn->getParameters()) {
                if (!first) sig += ", ";
                sig += p->getName() + ": " +
                       semantic::TypeChecker::typeToString(p->getType());
                first = false;
            }
            sig += ")";
            items.push_back({
                {"label",  fn->getName()},
                {"kind",   3},     // 3 = Function
                {"detail", sig}
            });
        }
        for (const auto& td : prog->getTypeDecls()) {
            items.push_back({
                {"label",  td->getTypeName()},
                {"kind",   7},     // 7 = Class
                {"detail", "type"}
            });
        }
    }

    // 3. Import-aware package completions
    auto docIt = documents_.find(uri);
    const std::string& content = (docIt != documents_.end()) ? docIt->second.content : std::string{};

    struct PkgFn { const char* label; const char* detail; };
    struct Pkg {
        const char* importName;
        std::vector<PkgFn> fns;
    };
    static const std::vector<Pkg> pkgs = {
        { "Base64", {
            {"encode", "encode(s: String) -> String"},
            {"decode", "decode(s: String) -> Option<String>"},
        }},
        { "Hash", {
            {"sha256sum", "sha256sum(s: String) -> String"},
            {"djb2",      "djb2(s: String) -> Int"},
            {"sdbm",      "sdbm(s: String) -> Int"},
        }},
        { "Log", {
            {"debug",     "debug(msg: String) -> Unit"},
            {"info",      "info(msg: String) -> Unit"},
            {"warn",      "warn(msg: String) -> Unit"},
            {"logError",  "logError(msg: String) -> Unit"},
            {"logAt",     "logAt(lvl: Level, minLvl: Level, msg: String) -> Unit"},
            {"logField",  "logField(msg: String, key: String, value: String) -> Unit"},
            {"logFields", "logFields(msg: String, pairs: Array<String>) -> Unit"},
        }},
        { "Rand", {
            {"seedRand",  "seedRand(s: Int) -> Unit"},
            {"nextInt",   "nextInt() -> Int"},
            {"nextBool",  "nextBool() -> Bool"},
            {"nextRange", "nextRange(lo: Int, hi: Int) -> Int"},
            {"choiceInt", "choiceInt(arr: Array<Int>) -> Int"},
            {"choiceStr", "choiceStr(arr: Array<String>) -> String"},
        }},
        { "UUID", {
            {"uuidV4",      "uuidV4() -> String"},
            {"isValidUUID", "isValidUUID(s: String) -> Bool"},
        }},
        { "Check", {
            {"genInt",      "genInt(lo: Int, hi: Int) -> Int"},
            {"genBool",     "genBool() -> Bool"},
            {"genString",   "genString(maxLen: Int) -> String"},
            {"checkReport", "checkReport(name: String, passed: Bool) -> Bool"},
            {"shrinkInt",   "shrinkInt(n: Int) -> Int"},
            {"shrinkString","shrinkString(s: String) -> String"},
        }},
        { "Cli", {
            {"argParse",          "argParse(argv: Array<String>) -> ArgResult"},
            {"argFlag",           "argFlag(r: ArgResult, name: String) -> String"},
            {"argHasFlag",        "argHasFlag(r: ArgResult, name: String) -> Bool"},
            {"argPositionals",    "argPositionals(r: ArgResult) -> Array<String>"},
            {"argPositionalCount","argPositionalCount(r: ArgResult) -> Int"},
            {"argFlagCount",      "argFlagCount(r: ArgResult) -> Int"},
        }},
        { "Collections", {
            {"dmInsert",   "dmInsert<V>(m: DMap<V>, k: String, v: V) -> DMap<V>"},
            {"dmGet",      "dmGet<V>(m: DMap<V>, k: String) -> Option<V>"},
            {"dmContains", "dmContains<V>(m: DMap<V>, k: String) -> Bool"},
            {"dmSize",     "dmSize<V>(m: DMap<V>) -> Int"},
            {"dmRemove",   "dmRemove<V>(m: DMap<V>, k: String) -> DMap<V>"},
            {"dsInsert",   "dsInsert(s: DSet, k: String) -> DSet"},
            {"dsMember",   "dsMember(s: DSet, k: String) -> Bool"},
            {"dsSize",     "dsSize(s: DSet) -> Int"},
            {"imInsert",   "imInsert<V>(m: IMap<V>, k: Int, v: V) -> IMap<V>"},
            {"imGet",      "imGet<V>(m: IMap<V>, k: Int) -> Option<V>"},
            {"imContains", "imContains<V>(m: IMap<V>, k: Int) -> Bool"},
            {"imSize",     "imSize<V>(m: IMap<V>) -> Int"},
            {"imRemove",   "imRemove<V>(m: IMap<V>, k: Int) -> IMap<V>"},
            {"isInsert",   "isInsert(s: ISet, k: Int) -> ISet"},
            {"isMember",   "isMember(s: ISet, k: Int) -> Bool"},
            {"isSize",     "isSize(s: ISet) -> Int"},
        }},
        { "Parsec", {
            {"pChar",   "pChar(c: String) -> BPar"},
            {"pStr",    "pStr(s: String) -> BPar"},
            {"pDigit",  "pDigit() -> BPar"},
            {"pLetter", "pLetter() -> BPar"},
            {"pInt",    "pInt() -> BPar"},
            {"pMany",   "pMany(p: BPar) -> BPar"},
            {"pMany1",  "pMany1(p: BPar) -> BPar"},
            {"pAlt",    "pAlt(p1: BPar, p2: BPar) -> BPar"},
            {"pSpaces", "pSpaces() -> BPar"},
            {"pLexeme", "pLexeme(p: BPar) -> BPar"},
            {"brIsOk",  "brIsOk(r: BRes) -> Bool"},
            {"brIsFail","brIsFail(r: BRes) -> Bool"},
            {"brGet",   "brGet(r: BRes, default: String) -> String"},
            {"brGetInt","brGetInt(r: BRes, default: Int) -> Int"},
        }},
        { "Regex", {
            {"parse",      "parse(pattern: String) -> BRe"},
            {"matches",    "matches(pattern: String, text: String) -> Bool"},
            {"search",     "search(pattern: String, text: String) -> Bool"},
            {"findSpan",   "findSpan(pattern: String, text: String) -> Option<Array<Int>>"},
            {"replace",    "replace(pattern: String, repl: String, text: String) -> String"},
            {"replaceAll", "replaceAll(pattern: String, repl: String, text: String) -> String"},
        }},
        { "Serde", {
            {"serdeNull",   "serdeNull() -> SerdeValue"},
            {"serdeBool",   "serdeBool(b: Bool) -> SerdeValue"},
            {"serdeInt",    "serdeInt(n: Int) -> SerdeValue"},
            {"serdeFloat",  "serdeFloat(f: Float) -> SerdeValue"},
            {"serdeStr",    "serdeStr(s: String) -> SerdeValue"},
            {"serdeArr",    "serdeArr(items: Array<SerdeValue>) -> SerdeValue"},
            {"serdeObj",    "serdeObj(fields: Array<{key: String, value: SerdeValue}>) -> SerdeValue"},
            {"serdeIsNull", "serdeIsNull(v: SerdeValue) -> Bool"},
            {"serdeIsStr",  "serdeIsStr(v: SerdeValue) -> Bool"},
            {"serdeIsInt",  "serdeIsInt(v: SerdeValue) -> Bool"},
            {"fromSerdeBool","fromSerdeBool(v: SerdeValue) -> Result<Bool, String>"},
            {"fromSerdeInt", "fromSerdeInt(v: SerdeValue) -> Result<Int, String>"},
            {"fromSerdeFloat","fromSerdeFloat(v: SerdeValue) -> Result<Float, String>"},
        }},
        { "SQLite", {
            {"sqliteOpen",       "sqliteOpen(path: String) -> Int"},
            {"sqliteClose",      "sqliteClose(h: Int) -> Unit"},
            {"sqliteExec",       "sqliteExec(h: Int, sql: String) -> Int"},
            {"sqliteQuery",      "sqliteQuery(h: Int, sql: String) -> String"},
            {"sqliteErrMsg",     "sqliteErrMsg(h: Int) -> String"},
            {"sqliteLastRowid",  "sqliteLastRowid(h: Int) -> Int"},
        }},
        { "Process", {
            {"getCwd",   "getCwd() -> String"},
            {"getPid",   "getPid() -> Int"},
            {"sleepMs",  "sleepMs(ms: Int) -> Unit"},
            {"makeDir",  "makeDir(path: String) -> Bool"},
        }},
    };

    for (const auto& pkg : pkgs) {
        std::string needle = std::string("\"") + pkg.importName + "\"";
        if (content.find(needle) != std::string::npos) {
            for (const auto& fn : pkg.fns) {
                items.push_back({
                    {"label",  fn.label},
                    {"kind",   3},
                    {"detail", fn.detail}
                });
            }
        }
    }

    return {{"isIncomplete", false}, {"items", items}};
}

// ── go-to-definition ─────────────────────────────────────────────────────────

json FirstLspServer::handleDefinition(const json& params) {
    auto uri  = params["textDocument"]["uri"].get<std::string>();
    int  line = params["position"]["line"].get<int>();
    int  col  = params["position"]["character"].get<int>();

    auto it = documents_.find(uri);
    if (it == documents_.end() || !it->second.compiler) return nullptr;

    std::string word = findWordAt(it->second.content, line, col);
    if (word.empty()) return nullptr;

    const auto* prog = it->second.compiler->getAST();
    if (!prog) return nullptr;

    auto makeLocation = [&](const SourceLocation& loc) -> json {
        // Use the same URI if the definition is in the current file
        std::string defUri = uri;
        if (!loc.getFile().empty() && loc.getFile() != uriToPath(uri))
            defUri = "file://" + loc.getFile();
        return {
            {"uri", defUri},
            {"range", makeRange(loc.getLine(), loc.getColumn(),
                                loc.getLine(), loc.getColumn() + word.size())}
        };
    };

    for (const auto& fn : prog->getFunctions())
        if (fn->getName() == word) return makeLocation(fn->getLocation());
    for (const auto& td : prog->getTypeDecls())
        if (td->getTypeName() == word) return makeLocation(td->getLocation());
    for (const auto& ax : prog->getFunctions()) // axioms stored as functions in AST
        if (ax->getName() == word) return makeLocation(ax->getLocation());

    return nullptr;
}

} // namespace lsp
} // namespace first
