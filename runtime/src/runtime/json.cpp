#include "first/runtime/gc_alloc.h"
#include <cstring>
#include <cstdint>
#include <cstdlib>
#include <cstdio>
#include <cmath>
#include <string>
#include <vector>
#include <sstream>
#include <iomanip>

// ── helpers ───────────────────────────────────────────────────────────────────

static char* json_strdup(const char* s) {
    if (!s) return nullptr;
    size_t n = std::strlen(s) + 1;
    char* p = static_cast<char*>(first_alloc(n));
    if (p) std::memcpy(p, s, n);
    return p;
}

// Array layout: [magic:i64][len:i64][elem0 elem1 ...]
//               pointer returned points to elem0
// Must match FIRST_ARRAY_MAGIC in stdlib.cpp so first_array_length() can read the header.
static const int64_t kArrayMagic = 0x4652535441525259LL;

static char* json_array_alloc(int64_t len, size_t elem_size) {
    size_t total = (size_t)16 + (size_t)len * elem_size;
    char* block = static_cast<char*>(first_alloc(total));
    if (!block) return nullptr;
    *reinterpret_cast<int64_t*>(block)      = kArrayMagic;
    *reinterpret_cast<int64_t*>(block + 8)  = len;
    return block + 16;
}

// ── CJsonNode ─────────────────────────────────────────────────────────────────

#define JNULL   0
#define JBOOL   1
#define JNUM    2
#define JSTR    3
#define JARR    4
#define JOBJ    5

struct CJsonNode {
    int64_t tag;
    union {
        int64_t  b;
        double   n;
        char*    s;
        struct { CJsonNode** items; int64_t len; } arr;
        struct { char** keys; CJsonNode** vals; int64_t len; } obj;
    };
};

static CJsonNode* json_alloc_node(int64_t tag) {
    auto* node = static_cast<CJsonNode*>(first_alloc(sizeof(CJsonNode)));
    if (!node) return nullptr;
    std::memset(node, 0, sizeof(CJsonNode));
    node->tag = tag;
    return node;
}

// ── Parser ────────────────────────────────────────────────────────────────────

struct JsonParser {
    const char* src;
    size_t      pos;
    size_t      len;

    char peek()  const { return pos < len ? src[pos] : '\0'; }
    char get()         { return pos < len ? src[pos++] : '\0'; }
    void skipWs()      {
        while (pos < len) {
            char c = src[pos];
            if (c == ' ' || c == '\t' || c == '\n' || c == '\r') ++pos;
            else break;
        }
    }

    CJsonNode* parseValue();
    CJsonNode* parseString();
    CJsonNode* parseNumber();
    CJsonNode* parseArray();
    CJsonNode* parseObject();
};

static unsigned hex4(const char* p) {
    unsigned v = 0;
    for (int i = 0; i < 4; ++i) {
        char c = p[i];
        unsigned d;
        if      (c >= '0' && c <= '9') d = (unsigned)(c - '0');
        else if (c >= 'a' && c <= 'f') d = (unsigned)(c - 'a') + 10;
        else if (c >= 'A' && c <= 'F') d = (unsigned)(c - 'A') + 10;
        else return 0xFFFF;
        v = v * 16 + d;
    }
    return v;
}

CJsonNode* JsonParser::parseString() {
    if (get() != '"') return nullptr; // skip opening quote
    std::string out;
    while (pos < len) {
        char c = get();
        if (c == '"') break;
        if (c == '\\') {
            char esc = get();
            switch (esc) {
                case '"':  out += '"';  break;
                case '\\': out += '\\'; break;
                case '/':  out += '/';  break;
                case 'b':  out += '\b'; break;
                case 'f':  out += '\f'; break;
                case 'n':  out += '\n'; break;
                case 'r':  out += '\r'; break;
                case 't':  out += '\t'; break;
                case 'u': {
                    if (pos + 4 > len) break;
                    unsigned cp = hex4(src + pos);
                    pos += 4;
                    // Simple UTF-8 encoding
                    if (cp < 0x80) {
                        out += (char)cp;
                    } else if (cp < 0x800) {
                        out += (char)(0xC0 | (cp >> 6));
                        out += (char)(0x80 | (cp & 0x3F));
                    } else {
                        out += (char)(0xE0 | (cp >> 12));
                        out += (char)(0x80 | ((cp >> 6) & 0x3F));
                        out += (char)(0x80 | (cp & 0x3F));
                    }
                    break;
                }
                default: out += esc; break;
            }
        } else {
            out += c;
        }
    }
    CJsonNode* node = json_alloc_node(JSTR);
    if (!node) return nullptr;
    node->s = json_strdup(out.c_str());
    return node;
}

CJsonNode* JsonParser::parseNumber() {
    size_t start = pos;
    if (pos < len && src[pos] == '-') ++pos;
    while (pos < len && src[pos] >= '0' && src[pos] <= '9') ++pos;
    if (pos < len && src[pos] == '.') {
        ++pos;
        while (pos < len && src[pos] >= '0' && src[pos] <= '9') ++pos;
    }
    if (pos < len && (src[pos] == 'e' || src[pos] == 'E')) {
        ++pos;
        if (pos < len && (src[pos] == '+' || src[pos] == '-')) ++pos;
        while (pos < len && src[pos] >= '0' && src[pos] <= '9') ++pos;
    }
    std::string tok(src + start, pos - start);
    CJsonNode* node = json_alloc_node(JNUM);
    if (!node) return nullptr;
    node->n = std::stod(tok);
    return node;
}

CJsonNode* JsonParser::parseArray() {
    if (get() != '[') return nullptr;
    skipWs();
    std::vector<CJsonNode*> items;
    if (peek() == ']') { get(); }
    else {
        while (true) {
            skipWs();
            CJsonNode* v = parseValue();
            if (!v) return nullptr;
            items.push_back(v);
            skipWs();
            char c = peek();
            if (c == ']') { get(); break; }
            if (c == ',') { get(); continue; }
            return nullptr; // malformed
        }
    }
    CJsonNode* node = json_alloc_node(JARR);
    if (!node) return nullptr;
    int64_t n = (int64_t)items.size();
    if (n > 0) {
        node->arr.items = static_cast<CJsonNode**>(first_alloc((size_t)n * sizeof(CJsonNode*)));
        if (!node->arr.items) return nullptr;
        for (int64_t i = 0; i < n; ++i) node->arr.items[i] = items[(size_t)i];
    } else {
        node->arr.items = nullptr;
    }
    node->arr.len = n;
    return node;
}

CJsonNode* JsonParser::parseObject() {
    if (get() != '{') return nullptr;
    skipWs();
    std::vector<std::string> keys;
    std::vector<CJsonNode*>  vals;
    if (peek() == '}') { get(); }
    else {
        while (true) {
            skipWs();
            if (peek() != '"') return nullptr;
            CJsonNode* kNode = parseString();
            if (!kNode || kNode->tag != JSTR) return nullptr;
            std::string key(kNode->s ? kNode->s : "");
            skipWs();
            if (get() != ':') return nullptr;
            skipWs();
            CJsonNode* v = parseValue();
            if (!v) return nullptr;
            keys.push_back(key);
            vals.push_back(v);
            skipWs();
            char c = peek();
            if (c == '}') { get(); break; }
            if (c == ',') { get(); continue; }
            return nullptr;
        }
    }
    CJsonNode* node = json_alloc_node(JOBJ);
    if (!node) return nullptr;
    int64_t n = (int64_t)keys.size();
    if (n > 0) {
        node->obj.keys = static_cast<char**>(first_alloc((size_t)n * sizeof(char*)));
        node->obj.vals = static_cast<CJsonNode**>(first_alloc((size_t)n * sizeof(CJsonNode*)));
        if (!node->obj.keys || !node->obj.vals) return nullptr;
        for (int64_t i = 0; i < n; ++i) {
            node->obj.keys[i] = json_strdup(keys[(size_t)i].c_str());
            node->obj.vals[i] = vals[(size_t)i];
        }
    } else {
        node->obj.keys = nullptr;
        node->obj.vals = nullptr;
    }
    node->obj.len = n;
    return node;
}

CJsonNode* JsonParser::parseValue() {
    skipWs();
    char c = peek();
    if (c == '"') return parseString();
    if (c == '{') return parseObject();
    if (c == '[') return parseArray();
    if (c == '-' || (c >= '0' && c <= '9')) return parseNumber();
    if (c == 't') {
        if (pos + 4 <= len && std::strncmp(src + pos, "true", 4) == 0) {
            pos += 4;
            CJsonNode* node = json_alloc_node(JBOOL);
            if (!node) return nullptr;
            node->b = 1;
            return node;
        }
        return nullptr;
    }
    if (c == 'f') {
        if (pos + 5 <= len && std::strncmp(src + pos, "false", 5) == 0) {
            pos += 5;
            CJsonNode* node = json_alloc_node(JBOOL);
            if (!node) return nullptr;
            node->b = 0;
            return node;
        }
        return nullptr;
    }
    if (c == 'n') {
        if (pos + 4 <= len && std::strncmp(src + pos, "null", 4) == 0) {
            pos += 4;
            return json_alloc_node(JNULL);
        }
        return nullptr;
    }
    return nullptr;
}

// ── Serializer ────────────────────────────────────────────────────────────────

static void serialize(const CJsonNode* node, std::string& out, int indent, int depth) {
    if (!node) { out += "null"; return; }
    switch (node->tag) {
        case JNULL: out += "null"; break;
        case JBOOL: out += node->b ? "true" : "false"; break;
        case JNUM: {
            double v = node->n;
            if (std::isinf(v) || std::isnan(v)) { out += "null"; break; }
            if (v == std::floor(v) && std::fabs(v) < 1e15) {
                // Print as integer if it has no fractional part
                std::ostringstream ss;
                ss << (int64_t)v;
                out += ss.str();
            } else {
                std::ostringstream ss;
                ss << std::setprecision(17) << v;
                out += ss.str();
            }
            break;
        }
        case JSTR: {
            const char* s = node->s ? node->s : "";
            out += '"';
            for (; *s; ++s) {
                unsigned char c = (unsigned char)*s;
                if      (c == '"')  out += "\\\"";
                else if (c == '\\') out += "\\\\";
                else if (c == '\n') out += "\\n";
                else if (c == '\r') out += "\\r";
                else if (c == '\t') out += "\\t";
                else if (c < 0x20) {
                    char buf[8];
                    std::snprintf(buf, sizeof(buf), "\\u%04x", (unsigned)c);
                    out += buf;
                } else out += (char)c;
            }
            out += '"';
            break;
        }
        case JARR: {
            out += '[';
            int64_t n = node->arr.len;
            for (int64_t i = 0; i < n; ++i) {
                if (indent > 0) {
                    out += '\n';
                    out.append((size_t)((depth + 1) * indent), ' ');
                }
                serialize(node->arr.items ? node->arr.items[i] : nullptr, out, indent, depth + 1);
                if (i + 1 < n) out += ',';
            }
            if (indent > 0 && n > 0) {
                out += '\n';
                out.append((size_t)(depth * indent), ' ');
            }
            out += ']';
            break;
        }
        case JOBJ: {
            out += '{';
            int64_t n = node->obj.len;
            for (int64_t i = 0; i < n; ++i) {
                if (indent > 0) {
                    out += '\n';
                    out.append((size_t)((depth + 1) * indent), ' ');
                }
                const char* k = (node->obj.keys && node->obj.keys[i]) ? node->obj.keys[i] : "";
                out += '"';
                for (const char* p = k; *p; ++p) {
                    if (*p == '"' || *p == '\\') out += '\\';
                    out += *p;
                }
                out += '"';
                out += indent > 0 ? ": " : ":";
                serialize(node->obj.vals ? node->obj.vals[i] : nullptr, out, indent, depth + 1);
                if (i + 1 < n) out += ',';
            }
            if (indent > 0 && n > 0) {
                out += '\n';
                out.append((size_t)(depth * indent), ' ');
            }
            out += '}';
            break;
        }
        default: out += "null"; break;
    }
}

// ── extern "C" API ────────────────────────────────────────────────────────────

extern "C" {

int64_t jsonBuiltinNull() {
    CJsonNode* node = json_alloc_node(JNULL);
    return (int64_t)(uintptr_t)node;
}

int64_t jsonBuiltinBool(int64_t b) {
    CJsonNode* node = json_alloc_node(JBOOL);
    if (!node) return 0;
    node->b = b ? 1 : 0;
    return (int64_t)(uintptr_t)node;
}

int64_t jsonBuiltinNum(double n) {
    CJsonNode* node = json_alloc_node(JNUM);
    if (!node) return 0;
    node->n = n;
    return (int64_t)(uintptr_t)node;
}

int64_t jsonBuiltinStr(const char* s) {
    CJsonNode* node = json_alloc_node(JSTR);
    if (!node) return 0;
    node->s = json_strdup(s ? s : "");
    return (int64_t)(uintptr_t)node;
}

int64_t jsonBuiltinParse(const char* s) {
    if (!s) return 0;
    size_t n = std::strlen(s);
    JsonParser p{s, 0, n};
    p.skipWs();
    CJsonNode* node = p.parseValue();
    return node ? (int64_t)(uintptr_t)node : (int64_t)(uintptr_t)json_alloc_node(JNULL);
}

int64_t jsonBuiltinIsNull(int64_t v) {
    if (!v) return 1;
    return ((CJsonNode*)(uintptr_t)v)->tag == JNULL ? 1 : 0;
}

int64_t jsonBuiltinIsBool(int64_t v) {
    if (!v) return 0;
    return ((CJsonNode*)(uintptr_t)v)->tag == JBOOL ? 1 : 0;
}

int64_t jsonBuiltinIsNum(int64_t v) {
    if (!v) return 0;
    return ((CJsonNode*)(uintptr_t)v)->tag == JNUM ? 1 : 0;
}

int64_t jsonBuiltinIsStr(int64_t v) {
    if (!v) return 0;
    return ((CJsonNode*)(uintptr_t)v)->tag == JSTR ? 1 : 0;
}

int64_t jsonBuiltinIsArray(int64_t v) {
    if (!v) return 0;
    return ((CJsonNode*)(uintptr_t)v)->tag == JARR ? 1 : 0;
}

int64_t jsonBuiltinIsObject(int64_t v) {
    if (!v) return 0;
    return ((CJsonNode*)(uintptr_t)v)->tag == JOBJ ? 1 : 0;
}

int64_t jsonBuiltinGetBool(int64_t v) {
    if (!v) return 0;
    CJsonNode* node = (CJsonNode*)(uintptr_t)v;
    return (node->tag == JBOOL) ? node->b : 0;
}

double jsonBuiltinGetNum(int64_t v) {
    if (!v) return 0.0;
    CJsonNode* node = (CJsonNode*)(uintptr_t)v;
    return (node->tag == JNUM) ? node->n : 0.0;
}

const char* jsonBuiltinGetStr(int64_t v) {
    if (!v) return "";
    CJsonNode* node = (CJsonNode*)(uintptr_t)v;
    if (node->tag != JSTR || !node->s) return "";
    return node->s;
}

int64_t jsonBuiltinGetField(int64_t v, const char* key) {
    if (!v || !key) return (int64_t)(uintptr_t)json_alloc_node(JNULL);
    CJsonNode* node = (CJsonNode*)(uintptr_t)v;
    if (node->tag != JOBJ) return (int64_t)(uintptr_t)json_alloc_node(JNULL);
    for (int64_t i = 0; i < node->obj.len; ++i) {
        if (node->obj.keys && node->obj.keys[i] && std::strcmp(node->obj.keys[i], key) == 0)
            return (int64_t)(uintptr_t)(node->obj.vals ? node->obj.vals[i] : json_alloc_node(JNULL));
    }
    return (int64_t)(uintptr_t)json_alloc_node(JNULL);
}

// Returns Array<Int> (each element is a CJsonNode* cast to int64_t)
void* jsonBuiltinGetArray(int64_t v) {
    if (!v) return json_array_alloc(0, sizeof(int64_t));
    CJsonNode* node = (CJsonNode*)(uintptr_t)v;
    if (node->tag != JARR) return json_array_alloc(0, sizeof(int64_t));
    int64_t n = node->arr.len;
    char* out = json_array_alloc(n, sizeof(int64_t));
    if (!out) return json_array_alloc(0, sizeof(int64_t));
    int64_t* arr = reinterpret_cast<int64_t*>(out);
    for (int64_t i = 0; i < n; ++i)
        arr[i] = node->arr.items ? (int64_t)(uintptr_t)node->arr.items[i] : 0;
    return out;
}

// Returns Array<String> of object keys
void* jsonBuiltinGetKeys(int64_t v) {
    if (!v) return json_array_alloc(0, sizeof(char*));
    CJsonNode* node = (CJsonNode*)(uintptr_t)v;
    if (node->tag != JOBJ) return json_array_alloc(0, sizeof(char*));
    int64_t n = node->obj.len;
    char* out = json_array_alloc(n, sizeof(char*));
    if (!out) return json_array_alloc(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i)
        arr[i] = json_strdup(node->obj.keys && node->obj.keys[i] ? node->obj.keys[i] : "");
    return out;
}

const char* jsonBuiltinToJson(int64_t v) {
    std::string out;
    serialize(v ? (CJsonNode*)(uintptr_t)v : nullptr, out, 0, 0);
    return json_strdup(out.c_str());
}

const char* jsonBuiltinFormatJson(int64_t v) {
    std::string out;
    serialize(v ? (CJsonNode*)(uintptr_t)v : nullptr, out, 2, 0);
    return json_strdup(out.c_str());
}

// Escape a string for JSON: returns content without surrounding quotes.
// Escapes \, ", and control characters.
const char* jsonBuiltinEscape(const char* s) {
    if (!s) return json_strdup("");
    std::string out;
    for (const char* p = s; *p; ++p) {
        unsigned char c = (unsigned char)*p;
        if      (c == '"')  out += "\\\"";
        else if (c == '\\') out += "\\\\";
        else if (c == '\n') out += "\\n";
        else if (c == '\r') out += "\\r";
        else if (c == '\t') out += "\\t";
        else if (c < 0x20) {
            char buf[8];
            std::snprintf(buf, sizeof(buf), "\\u%04x", (unsigned)c);
            out += buf;
        } else out += (char)c;
    }
    return json_strdup(out.c_str());
}

} // extern "C"
