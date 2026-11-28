#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <vector>
#include <unordered_map>
#include <filesystem>
#include <optional>
#include <algorithm>
#include <cstdlib>

#ifdef __APPLE__
#include <mach-o/dyld.h>
#include <limits.h>
#elif defined(__linux__)
#include <unistd.h>
#include <limits.h>
#endif

namespace fs = std::filesystem;

// ═══════════════════════════════════════════════════════════════════════════════
// Minimal JSON parser — objects and strings only
// ═══════════════════════════════════════════════════════════════════════════════

struct JsonNode {
    bool isStr = false;
    std::string str;
    std::vector<std::pair<std::string, JsonNode>> fields;

    std::string get(const std::string& key, const std::string& def = "") const {
        for (const auto& [k, v] : fields)
            if (k == key && v.isStr) return v.str;
        return def;
    }
    const JsonNode* getObj(const std::string& key) const {
        for (const auto& [k, v] : fields)
            if (k == key && !v.isStr) return &v;
        return nullptr;
    }
    void set(const std::string& key, const std::string& value) {
        for (auto& [k, v] : fields)
            if (k == key && v.isStr) { v.str = value; return; }
        JsonNode n; n.isStr = true; n.str = value;
        fields.push_back({key, std::move(n)});
    }
    void setObj(const std::string& key, JsonNode obj) {
        for (auto& [k, v] : fields)
            if (k == key && !v.isStr) { v = std::move(obj); return; }
        fields.push_back({key, std::move(obj)});
    }
};

static void skipWs(const std::string& s, size_t& i) {
    while (i < s.size() && (s[i]==' '||s[i]=='\t'||s[i]=='\n'||s[i]=='\r')) ++i;
}

static std::string parseJsonString(const std::string& s, size_t& i) {
    if (i >= s.size() || s[i] != '"') return "";
    ++i;
    std::string r;
    while (i < s.size() && s[i] != '"') {
        if (s[i] == '\\' && i + 1 < s.size()) {
            ++i;
            switch (s[i]) {
                case '"':  r += '"';  break;
                case '\\': r += '\\'; break;
                case '/':  r += '/';  break;
                case 'n':  r += '\n'; break;
                case 't':  r += '\t'; break;
                case 'r':  r += '\r'; break;
                default:   r += '\\'; r += s[i]; break;
            }
        } else {
            r += s[i];
        }
        ++i;
    }
    if (i < s.size()) ++i;
    return r;
}

static JsonNode parseJsonValue(const std::string& s, size_t& i);

static JsonNode parseJsonObject(const std::string& s, size_t& i) {
    JsonNode node;
    ++i; // skip '{'
    skipWs(s, i);
    while (i < s.size() && s[i] != '}') {
        if (s[i] != '"') break;
        std::string key = parseJsonString(s, i);
        skipWs(s, i);
        if (i < s.size() && s[i] == ':') ++i;
        skipWs(s, i);
        node.fields.push_back({key, parseJsonValue(s, i)});
        skipWs(s, i);
        if (i < s.size() && s[i] == ',') { ++i; skipWs(s, i); }
    }
    if (i < s.size()) ++i; // skip '}'
    return node;
}

static JsonNode parseJsonValue(const std::string& s, size_t& i) {
    skipWs(s, i);
    if (i >= s.size()) return {};
    if (s[i] == '"') {
        JsonNode n; n.isStr = true; n.str = parseJsonString(s, i); return n;
    }
    if (s[i] == '{') return parseJsonObject(s, i);
    // skip non-object, non-string values (numbers, booleans, null, arrays)
    while (i < s.size() && s[i]!=',' && s[i]!='}' && s[i]!=']') ++i;
    return {};
}

static JsonNode parseJson(const std::string& content) {
    size_t i = 0;
    skipWs(content, i);
    if (i < content.size() && content[i] == '{') return parseJsonObject(content, i);
    return {};
}

static std::string escapeJson(const std::string& s) {
    std::string r;
    for (char c : s) {
        if (c == '"')       r += "\\\"";
        else if (c == '\\') r += "\\\\";
        else if (c == '\n') r += "\\n";
        else if (c == '\t') r += "\\t";
        else                r += c;
    }
    return r;
}

static std::string toJson(const JsonNode& node, int indent = 0) {
    std::string pad(indent * 2, ' ');
    std::string pad2((indent + 1) * 2, ' ');
    if (node.isStr) return "\"" + escapeJson(node.str) + "\"";
    if (node.fields.empty()) return "{}";
    std::string r = "{\n";
    for (size_t i = 0; i < node.fields.size(); ++i) {
        const auto& [k, v] = node.fields[i];
        r += pad2 + "\"" + escapeJson(k) + "\": " + toJson(v, indent + 1);
        if (i + 1 < node.fields.size()) r += ",";
        r += "\n";
    }
    r += pad + "}";
    return r;
}

// ═══════════════════════════════════════════════════════════════════════════════
// Data structures
// ═══════════════════════════════════════════════════════════════════════════════

struct Dep {
    std::string path;
    std::string git;
    std::string tag;
    std::string branch;
    std::string commit;

    bool isLocal() const { return !path.empty(); }
    bool isGit()   const { return !git.empty(); }

    static Dep fromJson(const JsonNode& obj) {
        Dep d;
        d.path   = obj.get("path");
        d.git    = obj.get("git");
        d.tag    = obj.get("tag");
        d.branch = obj.get("branch");
        d.commit = obj.get("commit");
        return d;
    }

    JsonNode toJson() const {
        JsonNode n;
        if (!path.empty())   n.set("path",   path);
        if (!git.empty())    n.set("git",    git);
        if (!tag.empty())    n.set("tag",    tag);
        if (!branch.empty()) n.set("branch", branch);
        if (!commit.empty()) n.set("commit", commit);
        return n;
    }
};

struct Manifest {
    std::string name;
    std::string version = "0.1.0";
    std::string author;
    std::string description;
    std::string mainFile;
    std::vector<std::pair<std::string, Dep>> deps;

    static Manifest fromJson(const JsonNode& root) {
        Manifest m;
        m.name        = root.get("name");
        m.version     = root.get("version", "0.1.0");
        m.author      = root.get("author");
        m.description = root.get("description");
        m.mainFile    = root.get("main");
        if (const JsonNode* dn = root.getObj("dependencies"))
            for (const auto& [depName, node] : dn->fields)
                if (!node.isStr) m.deps.push_back({depName, Dep::fromJson(node)});
        return m;
    }

    JsonNode toJson() const {
        JsonNode root;
        root.set("name", name);
        root.set("version", version);
        if (!author.empty())      root.set("author", author);
        if (!description.empty()) root.set("description", description);
        if (!mainFile.empty())    root.set("main", mainFile);
        JsonNode dn;
        for (const auto& [n, d] : deps) dn.setObj(n, d.toJson());
        root.setObj("dependencies", dn);
        return root;
    }

    void addDep(const std::string& n, const Dep& d) {
        for (auto& [k, v] : deps) if (k == n) { v = d; return; }
        deps.push_back({n, d});
    }
};

// ─── File helpers ──────────────────────────────────────────────────────────────

static std::string readFile(const std::string& path) {
    std::ifstream f(path);
    if (!f) return "";
    std::ostringstream ss; ss << f.rdbuf();
    return ss.str();
}

static bool writeFile(const std::string& path, const std::string& content) {
    std::ofstream f(path);
    if (!f) return false;
    f << content;
    return true;
}

static std::optional<Manifest> loadManifest(const std::string& dir = ".") {
    std::string c = readFile(dir + "/fir.json");
    if (c.empty()) return std::nullopt;
    return Manifest::fromJson(parseJson(c));
}

static bool saveManifest(const Manifest& m, const std::string& dir = ".") {
    return writeFile(dir + "/fir.json", toJson(m.toJson()) + "\n");
}

static std::unordered_map<std::string, Dep> loadLockfile(const std::string& dir = ".") {
    std::unordered_map<std::string, Dep> locked;
    std::string c = readFile(dir + "/first.lock");
    if (c.empty()) return locked;
    for (const auto& [n, node] : parseJson(c).fields)
        if (!node.isStr) locked[n] = Dep::fromJson(node);
    return locked;
}

static bool saveLockfile(const std::unordered_map<std::string, Dep>& locked,
                         const std::string& dir = ".") {
    JsonNode root;
    for (const auto& [n, d] : locked) root.setObj(n, d.toJson());
    return writeFile(dir + "/first.lock", toJson(root) + "\n");
}

// ═══════════════════════════════════════════════════════════════════════════════
// Platform utilities
// ═══════════════════════════════════════════════════════════════════════════════

static std::string homeDir() {
    if (const char* h = std::getenv("HOME")) return h;
    return "";
}

static std::string firCacheDir() {
    return homeDir() + "/.fir/cache";
}

static std::string getSelfPath(const char* argv0) {
#ifdef __APPLE__
    char buf[PATH_MAX];
    uint32_t sz = PATH_MAX;
    if (_NSGetExecutablePath(buf, &sz) == 0) return buf;
#elif defined(__linux__)
    char buf[PATH_MAX];
    ssize_t len = readlink("/proc/self/exe", buf, PATH_MAX - 1);
    if (len > 0) { buf[len] = '\0'; return buf; }
#endif
    return argv0 ? argv0 : "";
}

static std::string findFirstc(const std::string& selfPath) {
    if (!selfPath.empty()) {
        fs::path sibling = fs::path(selfPath).parent_path() / "firstc";
        if (fs::exists(sibling)) return sibling.string();
    }
    if (const char* p = std::getenv("PATH")) {
        std::istringstream ss(p);
        std::string dir;
        while (std::getline(ss, dir, ':')) {
            fs::path c = fs::path(dir) / "firstc";
            if (fs::exists(c)) return c.string();
        }
    }
    return "firstc";
}

// ═══════════════════════════════════════════════════════════════════════════════
// Dep argument parsing
// ═══════════════════════════════════════════════════════════════════════════════

static bool looksLikeGitUrl(const std::string& s) {
    return s.rfind("https://", 0) == 0 || s.rfind("http://", 0) == 0
        || s.rfind("git@", 0) == 0
        || (s.size() > 4 && s.substr(s.size() - 4) == ".git");
}

static bool looksLikeLocalPath(const std::string& s) {
    return s.rfind("./", 0) == 0 || s.rfind("../", 0) == 0
        || (!s.empty() && s[0] == '/');
}

// "https://github.com/you/lib"  →  "github.com/you/lib"
static std::string urlToCachePath(const std::string& url) {
    std::string s = url;
    for (const std::string& pfx : {"https://", "http://", "git@"})
        if (s.rfind(pfx, 0) == 0) { s = s.substr(pfx.size()); break; }
    for (char& c : s) if (c == ':') c = '/';
    if (s.size() > 4 && s.substr(s.size() - 4) == ".git") s = s.substr(0, s.size() - 4);
    return s;
}

static std::string urlToName(const std::string& url) {
    std::string p = urlToCachePath(url);
    size_t sl = p.rfind('/');
    return sl != std::string::npos ? p.substr(sl + 1) : p;
}

struct ParsedDep { std::string name; Dep dep; bool valid = false; };

static ParsedDep parseDepArg(const std::string& arg) {
    ParsedDep pd;
    if (looksLikeGitUrl(arg)) {
        std::string url = arg, ref;
        char sep = '\0';
        size_t from = (url.find("://") != std::string::npos) ? url.find("://") + 3 : 0;
        size_t at   = url.find('@', from);
        size_t hash = url.find('#', from);
        if (at != std::string::npos && (hash == std::string::npos || at < hash)) {
            ref = url.substr(at + 1); url = url.substr(0, at); sep = '@';
        } else if (hash != std::string::npos) {
            ref = url.substr(hash + 1); url = url.substr(0, hash); sep = '#';
        }
        pd.name    = urlToName(url);
        pd.dep.git = url;
        if (!ref.empty()) { if (sep == '#') pd.dep.commit = ref; else pd.dep.tag = ref; }
        pd.valid = true;
    } else if (looksLikeLocalPath(arg)) {
        fs::path p(arg);
        std::string n = p.filename().string();
        if (n == "." || n == "..") {
            std::error_code ec;
            auto cp = fs::canonical(p, ec);
            if (!ec) n = cp.filename().string();
        }
        pd.name = n; pd.dep.path = arg; pd.valid = true;
    } else {
        std::cerr << "error: '" << arg << "' is not a git URL or local path\n"
                  << "  git:   https://github.com/you/lib[@tag|#commit]\n"
                  << "  local: ./path  ../path  /abs/path\n";
    }
    return pd;
}

// ═══════════════════════════════════════════════════════════════════════════════
// Git operations
// ═══════════════════════════════════════════════════════════════════════════════

static int runCmd(const std::string& cmd) { return std::system(cmd.c_str()); }

static std::string capture(const std::string& cmd) {
    FILE* p = popen(cmd.c_str(), "r");
    if (!p) return "";
    char buf[256];
    std::string r;
    while (fgets(buf, sizeof(buf), p)) r += buf;
    pclose(p);
    while (!r.empty() && (r.back() == '\n' || r.back() == '\r')) r.pop_back();
    return r;
}

static bool gitCloneOrFetch(const std::string& url, const fs::path& cacheDir) {
    if (fs::exists(cacheDir / ".git")) {
        return runCmd("git -C \"" + cacheDir.string() + "\" fetch --quiet 2>&1") == 0;
    }
    fs::create_directories(cacheDir.parent_path());
    std::cout << "  cloning " << url << " ...\n";
    return runCmd("git clone --quiet \"" + url + "\" \"" + cacheDir.string() + "\"") == 0;
}

static std::string gitCheckoutDep(const fs::path& cacheDir, const Dep& dep) {
    std::string ref = !dep.commit.empty() ? dep.commit
                    : !dep.tag.empty()    ? dep.tag
                    : !dep.branch.empty() ? dep.branch
                    : "";
    if (!ref.empty() &&
        runCmd("git -C \"" + cacheDir.string() + "\" checkout --quiet \"" + ref + "\" 2>&1") != 0)
        return "";
    return capture("git -C \"" + cacheDir.string() + "\" rev-parse HEAD");
}

static std::string installGitDep(const std::string& name, Dep& dep,
                                  std::unordered_map<std::string, Dep>& locked) {
    fs::path cacheDir = fs::path(firCacheDir()) / urlToCachePath(dep.git);
    if (!gitCloneOrFetch(dep.git, cacheDir)) {
        std::cerr << "error: failed to clone " << dep.git << "\n";
        return "";
    }
    std::string commit = gitCheckoutDep(cacheDir, dep);
    if (commit.empty()) {
        std::cerr << "error: checkout failed in " << cacheDir.string() << "\n";
        return "";
    }
    Dep l = dep; l.commit = commit;
    locked[name] = l;
    return cacheDir.string();
}

// ═══════════════════════════════════════════════════════════════════════════════
// Dep resolution → --lib-path arguments for firstc
// ═══════════════════════════════════════════════════════════════════════════════

struct ResolvedDep { std::string name, localPath; };

static std::vector<ResolvedDep> resolveDepPaths(const Manifest& m,
                                                 const std::unordered_map<std::string, Dep>&) {
    std::vector<ResolvedDep> out;
    for (const auto& [depName, dep] : m.deps) {
        if (dep.isLocal()) {
            if (!fs::exists(dep.path))
                std::cerr << "warning: local dep '" << depName << "' not found at " << dep.path << "\n";
            out.push_back({depName, dep.path});
        } else if (dep.isGit()) {
            fs::path cd = fs::path(firCacheDir()) / urlToCachePath(dep.git);
            if (!fs::exists(cd))
                std::cerr << "error: dep '" << depName << "' not installed (run 'fir install')\n";
            else
                out.push_back({depName, cd.string()});
        }
    }
    return out;
}

// ═══════════════════════════════════════════════════════════════════════════════
// Subcommands
// ═══════════════════════════════════════════════════════════════════════════════

static int cmdNew(const std::vector<std::string>& args, const std::string&) {
    if (args.empty()) { std::cerr << "usage: fir new <name>\n"; return 1; }
    const std::string& name = args[0];
    if (fs::exists(name)) { std::cerr << "error: '" << name << "' already exists\n"; return 1; }
    fs::create_directories(name);
    Manifest m; m.name = name;
    saveManifest(m, name);
    writeFile(name + "/main.first",
        "interaction main() {\n"
        "  print(\"Hello from " + name + "!\\n\");\n"
        "}\n");
    writeFile(name + "/.gitignore", "first.lock\n.fir/\nbuild/\n");
    runCmd("git init -q \"" + name + "\"");
    std::cout << "Created '" << name << "'\n"
              << "  " << name << "/fir.json\n"
              << "  " << name << "/main.first\n"
              << "\nGet started:\n"
              << "  cd " << name << " && fir run\n";
    return 0;
}

static int cmdInstall(const std::vector<std::string>& args, const std::string&) {
    auto manifest = loadManifest();
    if (!manifest) { std::cerr << "error: no fir.json found\n"; return 1; }
    auto locked = loadLockfile();
    bool changed = false;

    if (args.empty()) {
        if (manifest->deps.empty()) { std::cout << "No dependencies.\n"; return 0; }
        for (auto& [depName, dep] : manifest->deps) {
            if (dep.isGit()) {
                std::cout << "Installing " << depName << " ...\n";
                std::string p = installGitDep(depName, dep, locked);
                if (p.empty()) return 1;
                std::cout << "  → " << p << "\n";
                changed = true;
            } else if (dep.isLocal()) {
                if (!fs::exists(dep.path)) {
                    std::cerr << "error: local dep '" << depName << "' missing at " << dep.path << "\n";
                    return 1;
                }
                std::cout << depName << " → " << dep.path << " (local)\n";
            }
        }
    } else {
        ParsedDep pd = parseDepArg(args[0]);
        if (!pd.valid) return 1;
        if (pd.dep.isGit()) {
            std::cout << "Installing " << pd.name << " ...\n";
            std::string p = installGitDep(pd.name, pd.dep, locked);
            if (p.empty()) return 1;
            std::cout << "  → " << p << "\n";
            changed = true;
        } else {
            if (!fs::exists(pd.dep.path)) {
                std::cerr << "error: '" << pd.dep.path << "' does not exist\n";
                return 1;
            }
            std::cout << pd.name << " → " << pd.dep.path << " (local)\n";
        }
        manifest->addDep(pd.name, pd.dep);
        saveManifest(*manifest);
        std::cout << "Added '" << pd.name << "' to fir.json\n";
        changed = true;
    }

    if (changed) saveLockfile(locked);
    return 0;
}

static int doBuild(const Manifest& m, const std::unordered_map<std::string, Dep>& locked,
                   const std::string& selfPath, const std::string& outputName = "") {
    auto deps     = resolveDepPaths(m, locked);
    std::string mainFile = m.mainFile.empty() ? "main.first" : m.mainFile;
    if (!fs::exists(mainFile)) {
        std::cerr << "error: '" << mainFile << "' not found\n"
                  << "  set \"main\": \"src/main.first\" in fir.json to override\n";
        return 1;
    }
    std::string firstc = findFirstc(selfPath);
    std::string cmd = "\"" + firstc + "\" \"" + mainFile + "\"";
    for (const auto& d : deps) cmd += " --lib-path \"" + d.localPath + "\"";
    std::string out = outputName.empty() ? m.name : outputName;
    if (!out.empty()) cmd += " -o \"" + out + "\"";
    std::cout << "Building " << m.name << " ...\n";
    int rc = runCmd(cmd);
    if (rc != 0) { std::cerr << "Build failed.\n"; return rc; }
    std::cout << "Built " << out << "\n";
    return 0;
}

static int cmdBuild(const std::vector<std::string>& args, const std::string& selfPath) {
    auto m = loadManifest();
    if (!m) { std::cerr << "error: no fir.json found\n"; return 1; }
    auto locked = loadLockfile();
    std::string output;
    for (size_t i = 0; i < args.size(); ++i)
        if (args[i] == "-o" && i + 1 < args.size()) output = args[++i];
    return doBuild(*m, locked, selfPath, output);
}

static int cmdRun(const std::vector<std::string>& args, const std::string& selfPath) {
    auto m = loadManifest();
    if (!m) { std::cerr << "error: no fir.json found\n"; return 1; }
    auto locked = loadLockfile();
    int rc = doBuild(*m, locked, selfPath);
    if (rc != 0) return rc;
    std::string run = "./" + m->name;
    for (const auto& a : args) run += " \"" + a + "\"";
    return runCmd(run);
}

static int cmdAdd(const std::vector<std::string>& args, const std::string&) {
    if (args.empty()) { std::cerr << "usage: fir add <dep>\n"; return 1; }
    auto m = loadManifest();
    if (!m) { std::cerr << "error: no fir.json found\n"; return 1; }
    ParsedDep pd = parseDepArg(args[0]);
    if (!pd.valid) return 1;
    m->addDep(pd.name, pd.dep);
    saveManifest(*m);
    std::cout << "Added '" << pd.name << "' to fir.json (run 'fir install' to fetch)\n";
    return 0;
}

static void printHelp() {
    std::cout <<
        "fir - First package manager\n\n"
        "Usage: fir <command> [args]\n\n"
        "Commands:\n"
        "  new <name>        Create a new First project\n"
        "  build [-o <out>]  Build the current project\n"
        "  run               Build and run the current project\n"
        "  install [<dep>]   Install all deps, or add+install a dep\n"
        "  add <dep>         Add a dep to fir.json without installing\n\n"
        "Dep formats:\n"
        "  https://github.com/you/lib             git (default branch)\n"
        "  https://github.com/you/lib@v0.1.0      git + tag\n"
        "  https://github.com/you/lib#abc123      git + commit\n"
        "  ./my-lib   ../my-lib   /abs/path       local path\n\n"
        "Cache: ~/.fir/cache/\n";
}

int main(int argc, char* argv[]) {
    if (argc < 2) { printHelp(); return 0; }
    std::string cmd = argv[1];
    std::vector<std::string> args;
    for (int i = 2; i < argc; ++i) args.push_back(argv[i]);
    std::string self = getSelfPath(argv[0]);
    if (self.empty()) self = argv[0] ? argv[0] : "";

    if (cmd == "new")     return cmdNew(args, self);
    if (cmd == "build")   return cmdBuild(args, self);
    if (cmd == "run")     return cmdRun(args, self);
    if (cmd == "install") return cmdInstall(args, self);
    if (cmd == "add")     return cmdAdd(args, self);
    if (cmd == "--help" || cmd == "-h") { printHelp(); return 0; }
    if (cmd == "--version" || cmd == "-v") { std::cout << "fir 0.1.0\n"; return 0; }

    std::cerr << "fir: unknown command '" << cmd << "'\n"
              << "run 'fir --help' for usage\n";
    return 1;
}
