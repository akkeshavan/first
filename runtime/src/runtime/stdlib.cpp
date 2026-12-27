#include "first/runtime/stdlib.h"
#include "first/runtime/io.h"
#include "first/runtime/string.h"
#include "first/runtime/regex.h"
#include "first/runtime/gc_alloc.h"
#include <cmath>
#include <cctype>
#include <cstring>
#include <iostream>
#include <fstream>
#include <sstream>
#include <cstdlib>
#include <cstdio>
#include <algorithm>
#include <limits>
#include <map>
#include <vector>
#include <string>
#ifndef _WIN32
#include <dirent.h>
#include <sys/stat.h>
#include <ftw.h>
#include <glob.h>
#include <cerrno>
#endif

#ifndef _WIN32
#include <sys/socket.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <arpa/inet.h>
#include <netdb.h>
#include <unistd.h>
#include <fcntl.h>
#endif

namespace {

const size_t kLineBuf = 65536;
const size_t kFileBuf = 1024 * 1024;
thread_local char g_readLineBuf[kLineBuf];
thread_local char g_readFileBuf[kFileBuf];

void copy_to_cstr(const std::string& s, char* buf, size_t cap) {
    size_t n = std::min(s.size(), cap - 1);
    std::memcpy(buf, s.data(), n);
    buf[n] = '\0';
}

char* strdup_heap(const char* s) {
    if (!s) return nullptr;
    size_t n = std::strlen(s) + 1;
    char* p = static_cast<char*>(first_alloc(n));
    if (p) std::memcpy(p, s, n);
    return p;
}

} // namespace

extern "C" {

// --- I/O ---
const char* readLine(void) {
    std::string line;
    if (std::getline(std::cin, line)) {
        copy_to_cstr(line, g_readLineBuf, kLineBuf);
    } else {
        g_readLineBuf[0] = '\0';
    }
    return strdup_heap(g_readLineBuf);
}

const char* readFile(const char* filename) {
    if (!filename) return nullptr;
    std::ifstream f(filename);
    if (!f.is_open()) return nullptr;
    std::ostringstream oss;
    oss << f.rdbuf();
    std::string s = oss.str();
    size_t n = std::min(s.size(), kFileBuf - 1);
    std::memcpy(g_readFileBuf, s.data(), n);
    g_readFileBuf[n] = '\0';
    return g_readFileBuf;
}

void writeFile(const char* filename, const char* content) {
    if (!filename) return;
    std::ofstream f(filename);
    if (f.is_open() && content) f << content;
}

// --- Math (libm) ---
double first_sin(double x) { return std::sin(x); }
double first_cos(double x) { return std::cos(x); }
double first_tan(double x) { return std::tan(x); }
double first_sqrt(double x) { return std::sqrt(x); }
double first_pow(double base, double exp) { return std::pow(base, exp); }
double first_exp(double x) { return std::exp(x); }
double first_log(double x) { return std::log(x); }
double first_log10(double x) { return std::log10(x); }
double first_abs(double x) { return std::abs(x); }
double first_floor(double x) { return std::floor(x); }
double first_ceil(double x) { return std::ceil(x); }
double first_round(double x) { return std::round(x); }
double first_sign(double x) {
    if (x > 0) return 1.0;
    if (x < 0) return -1.0;
    return 0.0;
}
double first_min(double a, double b) { return std::min(a, b); }
double first_max(double a, double b) { return std::max(a, b); }
int64_t first_min_int(int64_t a, int64_t b) { return std::min(a, b); }
int64_t first_max_int(int64_t a, int64_t b) { return std::max(a, b); }
double first_pi(void) { return 3.14159265358979323846; }
double first_e(void) { return 2.71828182845904523536; }

// --- String ---
int64_t first_string_length(const char* s) {
    return s ? static_cast<int64_t>(std::strlen(s)) : 0;
}

char* first_string_concat(const char* s1, const char* s2) {
    if (!s1) s1 = "";
    if (!s2) s2 = "";
    size_t n1 = std::strlen(s1), n2 = std::strlen(s2);
    char* p = static_cast<char*>(first_alloc(n1 + n2 + 1));
    if (!p) return nullptr;
    std::memcpy(p, s1, n1);
    std::memcpy(p + n1, s2, n2 + 1);
    return p;
}

char* first_string_slice(const char* s, int64_t start, int64_t end) {
    if (!s) return strdup_heap("");
    int64_t len = static_cast<int64_t>(std::strlen(s));
    if (start < 0) start = 0;
    if (end > len) end = len;
    if (start >= end) return strdup_heap("");
    size_t n = static_cast<size_t>(end - start);
    char* p = static_cast<char*>(first_alloc(n + 1));
    if (!p) return nullptr;
    std::memcpy(p, s + start, n);
    p[n] = '\0';
    return p;
}

int64_t first_string_to_int(const char* s) {
    if (!s) return 0;
    return std::strtoll(s, nullptr, 10);
}

double first_string_to_float(const char* s) {
    if (!s) return 0.0;
    return std::strtod(s, nullptr);
}

char* first_int_to_string(int64_t n) {
    std::string s = std::to_string(n);
    return strdup_heap(s.c_str());
}

char* first_float_to_string(double x) {
    std::string s = std::to_string(x);
    return strdup_heap(s.c_str());
}

char* first_bool_to_string(int64_t b) {
    return strdup_heap(b ? "true" : "false");
}

int64_t first_float_to_int(double x) {
    return (int64_t)x;
}

double first_int_to_float(int64_t n) {
    return (double)n;
}

char* first_unit_to_string(int64_t) {
    return strdup_heap("()");
}

char* first_fmt(const char* tmpl, int64_t n, const char** args) {
    if (!tmpl) return strdup_heap("");
    std::string result;
    result.reserve(std::strlen(tmpl) + 64);
    int64_t argIdx = 0;
    for (const char* p = tmpl; *p; ++p) {
        if (p[0] == '{' && p[1] == '}') {
            if (argIdx < n && args && args[argIdx])
                result += args[argIdx];
            ++argIdx;
            ++p; // skip '}'
        } else {
            result += *p;
        }
    }
    return strdup_heap(result.c_str());
}

// --- JS-like string functions ---
int64_t first_string_char_at(const char* s, int64_t index) {
    if (!s || index < 0) return -1;
    size_t len = std::strlen(s);
    if (static_cast<size_t>(index) >= len) return -1;
    return static_cast<int64_t>(static_cast<unsigned char>(s[index]));
}

int64_t first_string_code_point_at(const char* s, int64_t index) {
    if (!s || index < 0) return -1;
    size_t len = std::strlen(s);
    if (static_cast<size_t>(index) >= len) return -1;
    unsigned char c = static_cast<unsigned char>(s[index]);
    if (c <= 0x7f) return c;
    if (c >= 0xc2 && c <= 0xdf && index + 1 < static_cast<int64_t>(len)) {
        return ((c & 0x1f) << 6) | (static_cast<unsigned char>(s[index + 1]) & 0x3f);
    }
    if (c >= 0xe0 && c <= 0xef && index + 2 < static_cast<int64_t>(len)) {
        return ((c & 0x0f) << 12) | ((static_cast<unsigned char>(s[index + 1]) & 0x3f) << 6) | (static_cast<unsigned char>(s[index + 2]) & 0x3f);
    }
    if (c >= 0xf0 && c <= 0xf4 && index + 3 < static_cast<int64_t>(len)) {
        return ((c & 0x07) << 18) | ((static_cast<unsigned char>(s[index + 1]) & 0x3f) << 12) | ((static_cast<unsigned char>(s[index + 2]) & 0x3f) << 6) | (static_cast<unsigned char>(s[index + 3]) & 0x3f);
    }
    return static_cast<int64_t>(c);
}

char* first_string_from_char_code(int64_t code) {
    if (code < 0 || code > 0x10ffff) return strdup_heap("");
    char buf[5] = {};
    if (code < 0x80) {
        buf[0] = static_cast<char>(code);
    } else if (code < 0x800) {
        buf[0] = static_cast<char>(0xc0 | (code >> 6));
        buf[1] = static_cast<char>(0x80 | (code & 0x3f));
    } else if (code < 0x10000) {
        buf[0] = static_cast<char>(0xe0 | (code >> 12));
        buf[1] = static_cast<char>(0x80 | ((code >> 6) & 0x3f));
        buf[2] = static_cast<char>(0x80 | (code & 0x3f));
    } else {
        buf[0] = static_cast<char>(0xf0 | (code >> 18));
        buf[1] = static_cast<char>(0x80 | ((code >> 12) & 0x3f));
        buf[2] = static_cast<char>(0x80 | ((code >> 6) & 0x3f));
        buf[3] = static_cast<char>(0x80 | (code & 0x3f));
    }
    return strdup_heap(buf);
}

int64_t first_string_index_of(const char* s, const char* search, int64_t from) {
    if (!s || !search) return -1;
    size_t len = std::strlen(s);
    size_t slen = std::strlen(search);
    if (slen == 0) return static_cast<int64_t>(from < 0 ? 0 : (static_cast<size_t>(from) > len ? len : static_cast<size_t>(from)));
    if (from < 0) from = 0;
    if (static_cast<size_t>(from) >= len) return -1;
    const char* p = std::strstr(s + from, search);
    if (!p) return -1;
    return static_cast<int64_t>(p - s);
}

int64_t first_string_last_index_of(const char* s, const char* search, int64_t from) {
    if (!s || !search) return -1;
    int64_t len = static_cast<int64_t>(std::strlen(s));
    size_t slen = std::strlen(search);
    if (slen == 0) return (from < 0 || from > len) ? len : from;
    if (from < 0) from = len;
    if (from > len) from = len;
    for (int64_t i = from - static_cast<int64_t>(slen); i >= 0; --i) {
        if (std::strncmp(s + i, search, slen) == 0) return i;
    }
    return -1;
}

int64_t first_string_includes(const char* s, const char* search, int64_t position) {
    return first_string_index_of(s, search, position) >= 0 ? 1 : 0;
}

int64_t first_string_starts_with(const char* s, const char* search, int64_t position) {
    if (!s || !search) return 0;
    size_t len = std::strlen(s);
    size_t slen = std::strlen(search);
    if (position < 0) position = 0;
    if (static_cast<size_t>(position) + slen > len) return 0;
    return std::strncmp(s + position, search, slen) == 0 ? 1 : 0;
}

int64_t first_string_ends_with(const char* s, const char* search, int64_t end_position) {
    if (!s || !search) return 0;
    int64_t len = static_cast<int64_t>(std::strlen(s));
    size_t slen = std::strlen(search);
    if (end_position < 0 || end_position > len) end_position = len;
    if (static_cast<size_t>(end_position) < slen) return 0;
    return std::strncmp(s + end_position - static_cast<int64_t>(slen), search, slen) == 0 ? 1 : 0;
}

char* first_string_to_lower(const char* s) {
    if (!s) return strdup_heap("");
    std::string t(s);
    for (char& c : t) c = static_cast<char>(std::tolower(static_cast<unsigned char>(c)));
    return strdup_heap(t.c_str());
}

char* first_string_to_upper(const char* s) {
    if (!s) return strdup_heap("");
    std::string t(s);
    for (char& c : t) c = static_cast<char>(std::toupper(static_cast<unsigned char>(c)));
    return strdup_heap(t.c_str());
}

static bool is_ascii_space(unsigned char c) {
    return c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v';
}

char* first_string_trim(const char* s) {
    if (!s) return strdup_heap("");
    size_t len = std::strlen(s);
    size_t start = 0;
    while (start < len && is_ascii_space(static_cast<unsigned char>(s[start]))) ++start;
    size_t end = len;
    while (end > start && is_ascii_space(static_cast<unsigned char>(s[end - 1]))) --end;
    if (start >= end) return strdup_heap("");
    size_t n = end - start;
    char* p = static_cast<char*>(first_alloc(n + 1));
    if (!p) return nullptr;
    std::memcpy(p, s + start, n);
    p[n] = '\0';
    return p;
}

char* first_string_trim_start(const char* s) {
    if (!s) return strdup_heap("");
    size_t len = std::strlen(s);
    size_t start = 0;
    while (start < len && is_ascii_space(static_cast<unsigned char>(s[start]))) ++start;
    if (start >= len) return strdup_heap("");
    size_t n = len - start;
    char* p = static_cast<char*>(first_alloc(n + 1));
    if (!p) return nullptr;
    std::memcpy(p, s + start, n + 1);
    return p;
}

char* first_string_trim_end(const char* s) {
    if (!s) return strdup_heap("");
    size_t len = std::strlen(s);
    size_t end = len;
    while (end > 0 && is_ascii_space(static_cast<unsigned char>(s[end - 1]))) --end;
    if (end == 0) return strdup_heap("");
    char* p = static_cast<char*>(first_alloc(end + 1));
    if (!p) return nullptr;
    std::memcpy(p, s, end);
    p[end] = '\0';
    return p;
}

char* first_string_pad_start(const char* s, int64_t target_length, const char* pad_string) {
    if (!s) s = "";
    if (!pad_string || !*pad_string) pad_string = " ";
    int64_t len = static_cast<int64_t>(std::strlen(s));
    if (target_length <= len) return strdup_heap(s);
    size_t pad_len = std::strlen(pad_string);
    size_t need = static_cast<size_t>(target_length - len);
    size_t n = static_cast<size_t>(target_length) + 1;
    char* p = static_cast<char*>(first_alloc(n));
    if (!p) return nullptr;
    size_t i = 0;
    while (i < need) {
        size_t take = std::min(pad_len, need - i);
        std::memcpy(p + i, pad_string, take);
        i += take;
    }
    std::memcpy(p + need, s, static_cast<size_t>(len) + 1);
    return p;
}

char* first_string_pad_end(const char* s, int64_t target_length, const char* pad_string) {
    if (!s) s = "";
    if (!pad_string || !*pad_string) pad_string = " ";
    int64_t len = static_cast<int64_t>(std::strlen(s));
    if (target_length <= len) return strdup_heap(s);
    size_t pad_len = std::strlen(pad_string);
    size_t need = static_cast<size_t>(target_length - len);
    size_t n = static_cast<size_t>(target_length) + 1;
    char* p = static_cast<char*>(first_alloc(n));
    if (!p) return nullptr;
    std::memcpy(p, s, static_cast<size_t>(len) + 1);
    size_t i = 0;
    while (i < need) {
        size_t take = std::min(pad_len, need - i);
        std::memcpy(p + static_cast<size_t>(len) + i, pad_string, take);
        i += take;
    }
    p[target_length] = '\0';
    return p;
}

char* first_string_repeat(const char* s, int64_t count) {
    if (!s) return strdup_heap("");
    if (count <= 0) return strdup_heap("");
    size_t len = std::strlen(s);
    if (len == 0) return strdup_heap("");
    size_t total = static_cast<size_t>(count) * len;
    if (total > 1024 * 1024 * 1024) return nullptr;  // avoid overflow
    char* p = static_cast<char*>(first_alloc(total + 1));
    if (!p) return nullptr;
    for (int64_t i = 0; i < count; ++i) std::memcpy(p + i * len, s, len);
    p[total] = '\0';
    return p;
}

char* first_string_normalize(const char* s, const char* form) {
    if (!s) return strdup_heap("");
    (void)form;  // NFC/NFD/NFKC/NFKD not implemented; return copy
    return strdup_heap(s);
}

// --- String Comparison (exposed to First) ---
// Note: The low-level C functions are in string.cpp
// These wrappers use the same signatures for consistency
bool stringEquals(const char* a, const char* b) {
    return first_string_equals(a, b);
}

int64_t stringCompare(const char* a, const char* b) {
    return first_string_compare(a, b);
}

// --- Regular Expressions (exposed to First) ---
// Returns 1 if matches, 0 if not, -1 on error
int64_t regexMatches(const char* str, const char* pattern) {
    return first_regex_matches(str, pattern);
}

// Returns index of first match, or -1 if not found
int64_t regexSearch(const char* str, const char* pattern) {
    return first_regex_search(str, pattern);
}

// Replace first occurrence
char* regexReplace(const char* str, const char* pattern, const char* replacement) {
    return first_regex_replace(str, pattern, replacement);
}

// Replace all occurrences
char* regexReplaceAll(const char* str, const char* pattern, const char* replacement) {
    return first_regex_replace_all(str, pattern, replacement);
}

// Split string by pattern
// Returns count via count_out parameter
char** regexSplit(const char* str, const char* pattern, int64_t* count_out) {
    return first_regex_split(str, pattern, count_out);
}

// Extract capturing group (0 = whole match, 1+ = groups)
char* regexExtract(const char* str, const char* pattern, int64_t group_index) {
    return first_regex_extract(str, pattern, group_index);
}

// --- Array ---
// Runtime heap-array convention:
// - Arrays returned from runtime helpers are backed by a heap block with a small header:
//     [ int64 magic, int64 len, ...data... ]
// - The public pointer points to the first element (immediately after the header).
// This allows `first_array_length(arr, 0)` to recover the length later.
static constexpr int64_t FIRST_ARRAY_MAGIC = 0x4652535441525259LL; // "FRSTARRY" (arbitrary)
static inline char* first_array_alloc_with_len(int64_t len, size_t elem_size) {
    if (len < 0) len = 0;
    size_t bytes = static_cast<size_t>(len) * elem_size;
    char* base = static_cast<char*>(first_alloc(sizeof(int64_t) * 2 + bytes));
    if (!base) return nullptr;
    reinterpret_cast<int64_t*>(base)[0] = FIRST_ARRAY_MAGIC;
    reinterpret_cast<int64_t*>(base)[1] = len;
    return base + sizeof(int64_t) * 2;
}

static inline int64_t first_array_len_from_ptr(const void* arr) {
    if (!arr) return 0;
    const char* data = static_cast<const char*>(arr);
    const char* base = data - sizeof(int64_t) * 2;
    const int64_t* hdr = reinterpret_cast<const int64_t*>(base);
    if (hdr[0] != FIRST_ARRAY_MAGIC) return 0;
    return hdr[1];
}

int64_t first_array_length(const void* arr, int64_t known_len) {
    // If caller knows the length (e.g. stack-backed literal) it may pass it here.
    // Otherwise pass 0 and we'll read it from the heap header.
    if (known_len != 0) return known_len;
    return first_array_len_from_ptr(arr);
}

int64_t first_array_reduce_int_sum(const int64_t* arr, int64_t len) {
    if (!arr || len <= 0) return 0;
    int64_t sum = 0;
    for (int64_t i = 0; i < len; ++i) sum += arr[i];
    return sum;
}

int64_t* first_array_map_int_double(const int64_t* arr, int64_t len) {
    if (!arr || len <= 0) return nullptr;
    char* out_bytes = first_array_alloc_with_len(len, sizeof(int64_t));
    int64_t* out = reinterpret_cast<int64_t*>(out_bytes);
    if (!out) return nullptr;
    for (int64_t i = 0; i < len; ++i) out[i] = arr[i] * 2;
    return out;
}

int64_t* first_array_filter_int_positive(const int64_t* arr, int64_t len, int64_t* out_len) {
    if (!arr || !out_len) { if (out_len) *out_len = 0; return nullptr; }
    std::vector<int64_t> tmp;
    for (int64_t i = 0; i < len; ++i) if (arr[i] > 0) tmp.push_back(arr[i]);
    *out_len = static_cast<int64_t>(tmp.size());
    if (tmp.empty()) return nullptr;
    char* out_bytes = first_array_alloc_with_len(*out_len, sizeof(int64_t));
    int64_t* out = reinterpret_cast<int64_t*>(out_bytes);
    if (!out) return nullptr;
    for (size_t i = 0; i < tmp.size(); ++i) out[i] = tmp[i];
    return out;
}

void* first_array_insert_at(const void* arr, int64_t len, int64_t pos, const void* value, size_t elem_size) {
    if (!arr || !value || elem_size == 0) return nullptr;
    if (pos < 0 || pos > len) return nullptr;
    const char* src = static_cast<const char*>(arr);
    size_t new_len = static_cast<size_t>(len) + 1;
    char* out = first_array_alloc_with_len(static_cast<int64_t>(new_len), elem_size);
    if (!out) return nullptr;
    for (int64_t i = 0; i < pos; ++i)
        std::memcpy(out + i * elem_size, src + i * elem_size, elem_size);
    std::memcpy(out + pos * elem_size, value, elem_size);
    for (int64_t i = pos; i < len; ++i)
        std::memcpy(out + (i + 1) * elem_size, src + i * elem_size, elem_size);
    return out;
}

void* first_array_delete_at(const void* arr, int64_t len, int64_t pos, size_t elem_size) {
    if (!arr || elem_size == 0 || len <= 0) return nullptr;
    if (pos < 0 || pos >= len) return nullptr;
    const char* src = static_cast<const char*>(arr);
    size_t new_len = static_cast<size_t>(len) - 1;
    char* out = first_array_alloc_with_len(static_cast<int64_t>(new_len), elem_size);
    if (!out) return nullptr;
    for (int64_t i = 0; i < pos; ++i)
        std::memcpy(out + i * elem_size, src + i * elem_size, elem_size);
    for (int64_t i = pos + 1; i < len; ++i)
        std::memcpy(out + (i - 1) * elem_size, src + i * elem_size, elem_size);
    return out;
}

// Create an empty heap array (used by the IR for empty array literals [])
void* first_array_create_empty(int64_t elem_size) {
    if (elem_size <= 0) elem_size = 8;
    return first_array_alloc_with_len(0, static_cast<size_t>(elem_size));
}

// Allocate a heap array of n elements (used by the IR for non-empty array literals)
void* first_array_alloc(int64_t len, int64_t elem_size) {
    if (len < 0) len = 0;
    if (elem_size <= 0) elem_size = 8;
    return first_array_alloc_with_len(len, static_cast<size_t>(elem_size));
}

// Take first n elements of an array
void* first_array_take(const void* arr, int64_t n, int64_t elem_size) {
    if (!arr || elem_size <= 0) return first_array_alloc_with_len(0, elem_size > 0 ? static_cast<size_t>(elem_size) : 8);
    int64_t len = first_array_len_from_ptr(arr);
    if (n <= 0) return first_array_alloc_with_len(0, static_cast<size_t>(elem_size));
    int64_t take_len = (n < len) ? n : len;
    char* out = first_array_alloc_with_len(take_len, static_cast<size_t>(elem_size));
    if (!out) return first_array_alloc_with_len(0, static_cast<size_t>(elem_size));
    std::memcpy(out, arr, static_cast<size_t>(take_len) * static_cast<size_t>(elem_size));
    return out;
}

// Drop first n elements of an array
void* first_array_drop(const void* arr, int64_t n, int64_t elem_size) {
    if (!arr || elem_size <= 0) return first_array_alloc_with_len(0, elem_size > 0 ? static_cast<size_t>(elem_size) : 8);
    int64_t len = first_array_len_from_ptr(arr);
    if (n <= 0) {
        char* out = first_array_alloc_with_len(len, static_cast<size_t>(elem_size));
        if (!out) return first_array_alloc_with_len(0, static_cast<size_t>(elem_size));
        std::memcpy(out, arr, static_cast<size_t>(len) * static_cast<size_t>(elem_size));
        return out;
    }
    if (n >= len) return first_array_alloc_with_len(0, static_cast<size_t>(elem_size));
    int64_t out_len = len - n;
    char* out = first_array_alloc_with_len(out_len, static_cast<size_t>(elem_size));
    if (!out) return first_array_alloc_with_len(0, static_cast<size_t>(elem_size));
    std::memcpy(out, static_cast<const char*>(arr) + static_cast<size_t>(n) * static_cast<size_t>(elem_size),
        static_cast<size_t>(out_len) * static_cast<size_t>(elem_size));
    return out;
}

// --- New String built-ins ---
void* first_string_split(const char* s, const char* sep) {
    if (!s || !sep) return first_array_alloc_with_len(0, sizeof(char*));
    std::string str(s), delim(sep);
    std::vector<std::string> parts;
    if (delim.empty()) {
        for (char c : str) parts.push_back(std::string(1, c));
    } else {
        size_t pos = 0, found;
        while ((found = str.find(delim, pos)) != std::string::npos) {
            parts.push_back(str.substr(pos, found - pos));
            pos = found + delim.size();
        }
        parts.push_back(str.substr(pos));
    }
    int64_t n = static_cast<int64_t>(parts.size());
    char* out = first_array_alloc_with_len(n, sizeof(char*));
    if (!out) return first_array_alloc_with_len(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i) arr[i] = strdup_heap(parts[static_cast<size_t>(i)].c_str());
    return out;
}

void* first_string_lines(const char* s) {
    return first_string_split(s, "\n");
}

char* first_string_replace(const char* s, const char* from, const char* to) {
    if (!s || !from || !to) return strdup_heap(s ? s : "");
    std::string str(s), f(from), t(to);
    size_t pos = str.find(f);
    if (pos == std::string::npos) return strdup_heap(s);
    str.replace(pos, f.size(), t);
    return strdup_heap(str.c_str());
}

char* first_string_replace_all(const char* s, const char* from, const char* to) {
    if (!s || !from || !to) return strdup_heap(s ? s : "");
    std::string str(s), f(from), t(to);
    if (f.empty()) return strdup_heap(s);
    size_t pos = 0;
    while ((pos = str.find(f, pos)) != std::string::npos) {
        str.replace(pos, f.size(), t);
        pos += t.size();
    }
    return strdup_heap(str.c_str());
}

char* first_string_join(const void* parts, const char* sep) {
    if (!parts) return strdup_heap("");
    int64_t n = first_array_len_from_ptr(parts);
    const char* const* arr = reinterpret_cast<const char* const*>(parts);
    std::string result, delim(sep ? sep : "");
    for (int64_t i = 0; i < n; ++i) {
        if (i > 0) result += delim;
        if (arr[i]) result += arr[i];
    }
    return strdup_heap(result.c_str());
}

// --- Stdio additions ---
int64_t first_read_int() {
    int64_t v = 0;
    std::cin >> v;
    std::cin.ignore(std::numeric_limits<std::streamsize>::max(), '\n');
    return v;
}

double first_read_float() {
    double v = 0.0;
    std::cin >> v;
    std::cin.ignore(std::numeric_limits<std::streamsize>::max(), '\n');
    return v;
}

void first_eprintln(const char* s) {
    if (s) std::fprintf(stderr, "%s\n", s);
}

// --- IO additions ---
void first_append_file(const char* path, const char* content) {
    if (!path || !content) return;
    std::ofstream f(path, std::ios::app);
    if (f.is_open()) f << content;
}

int64_t first_file_exists(const char* path) {
    if (!path) return 0;
    std::ifstream f(path);
    return f.good() ? 1 : 0;
}

void first_delete_file(const char* path) {
    if (path) std::remove(path);
}

char* first_legacy_getcwd() {
    char buf[4096];
    if (getcwd(buf, sizeof(buf))) return strdup_heap(buf);
    return strdup_heap("");
}

int64_t first_legacy_makedir(const char* path) {
    if (!path) return 0;
#ifndef _WIN32
    return mkdir(path, 0755) == 0 ? 1 : 0;
#else
    return _mkdir(path) == 0 ? 1 : 0;
#endif
}

// Aliases for first-process package (export interaction getCwd/makeDir without body)
char* getCwd() { return first_legacy_getcwd(); }
int64_t makeDir(const char* path) { return first_legacy_makedir(path); }

int64_t getPid() {
#ifndef _WIN32
    return static_cast<int64_t>(getpid());
#else
    return static_cast<int64_t>(GetCurrentProcessId());
#endif
}

void* first_list_dir(const char* path) {
    if (!path) return first_array_alloc_with_len(0, sizeof(char*));
    std::vector<std::string> entries;
#ifndef _WIN32
    DIR* dir = opendir(path);
    if (!dir) return first_array_alloc_with_len(0, sizeof(char*));
    struct dirent* entry;
    while ((entry = readdir(dir)) != nullptr) {
        std::string name(entry->d_name);
        if (name != "." && name != "..") entries.push_back(name);
    }
    closedir(dir);
#endif
    int64_t n = static_cast<int64_t>(entries.size());
    char* out = first_array_alloc_with_len(n, sizeof(char*));
    if (!out) return first_array_alloc_with_len(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i) arr[i] = strdup_heap(entries[static_cast<size_t>(i)].c_str());
    return out;
}

// --- OS additions ---
static int g_first_argc = 0;
static char** g_first_argv = nullptr;
void first_set_args(int argc, char** argv) { g_first_argc = argc; g_first_argv = argv; }

void* first_get_args() {
    int64_t n = static_cast<int64_t>(g_first_argc);
    char* out = first_array_alloc_with_len(n, sizeof(char*));
    if (!out) return first_array_alloc_with_len(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i) arr[i] = strdup_heap(g_first_argv[i]);
    return out;
}

char* first_get_env(const char* key) {
    if (!key) return strdup_heap("");
    const char* val = std::getenv(key);
    return strdup_heap(val ? val : "");
}

void first_exit(int64_t code) {
    std::exit(static_cast<int>(code));
}

// --- Socket (TCP client) ---
int64_t first_socket_connect(const char* host, int64_t port) {
#ifndef _WIN32
    if (!host || port < 0 || port > 65535) return -1;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) return -1;
    struct hostent* he = gethostbyname(host);
    if (!he) { close(fd); return -1; }
    struct sockaddr_in addr;
    std::memset(&addr, 0, sizeof(addr));
    addr.sin_family = AF_INET;
    addr.sin_port = htons(static_cast<uint16_t>(port));
    std::memcpy(&addr.sin_addr, he->h_addr, static_cast<size_t>(he->h_length));
    if (connect(fd, reinterpret_cast<struct sockaddr*>(&addr), sizeof(addr)) < 0) {
        close(fd);
        return -1;
    }
    return static_cast<int64_t>(fd);
#else
    (void)host;
    (void)port;
    return -1;
#endif
}

int64_t first_socket_send(int64_t fd, const char* buf) {
#ifndef _WIN32
    if (fd < 0 || !buf) return -1;
    size_t len = std::strlen(buf);
    ssize_t n = send(static_cast<int>(fd), buf, len, 0);
    return n >= 0 ? static_cast<int64_t>(n) : -1;
#else
    (void)fd;
    (void)buf;
    return -1;
#endif
}

int64_t first_socket_recv(int64_t fd, char* buf, int64_t cap) {
#ifndef _WIN32
    if (fd < 0 || !buf || cap <= 0) return -1;
    ssize_t n = recv(static_cast<int>(fd), buf, static_cast<size_t>(cap - 1), 0);
    if (n <= 0) return n;
    buf[n] = '\0';
    return static_cast<int64_t>(n);
#else
    (void)fd;
    (void)buf;
    (void)cap;
    return -1;
#endif
}

static thread_local char g_socket_recv_buf[kLineBuf];

const char* first_socket_recv_str(int64_t fd) {
#ifndef _WIN32
    if (fd < 0) return nullptr;
    ssize_t n = recv(static_cast<int>(fd), g_socket_recv_buf, kLineBuf - 1, 0);
    if (n <= 0) { g_socket_recv_buf[0] = '\0'; return g_socket_recv_buf; }
    g_socket_recv_buf[n] = '\0';
    return g_socket_recv_buf;
#else
    (void)fd;
    return nullptr;
#endif
}

void first_socket_close(int64_t fd) {
#ifndef _WIN32
    if (fd >= 0) close(static_cast<int>(fd));
#else
    (void)fd;
#endif
}

int64_t first_socket_listen(const char* host, int64_t port) {
#ifndef _WIN32
    if (port <= 0 || port > 65535) return -1;
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) return -1;
    int opt = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));
    struct sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(static_cast<uint16_t>(port));
    addr.sin_addr.s_addr = (host && host[0]) ? inet_addr(host) : htonl(INADDR_ANY);
    if (bind(fd, reinterpret_cast<struct sockaddr*>(&addr), sizeof(addr)) != 0) { close(fd); return -1; }
    if (listen(fd, 64) != 0) { close(fd); return -1; }
    return static_cast<int64_t>(fd);
#else
    (void)host; (void)port;
    return -1;
#endif
}

int64_t first_socket_accept(int64_t listener) {
#ifndef _WIN32
    if (listener < 0) return -1;
    int cfd = accept(static_cast<int>(listener), nullptr, nullptr);
    return static_cast<int64_t>(cfd);
#else
    (void)listener;
    return -1;
#endif
}

// --- HTTP (minimal: socket + simple GET/POST) ---
static char* http_via_socket(const char* url, const char* method, const char* body) {
    (void)url;
    (void)method;
    (void)body;
    return nullptr;  // TODO: parse URL, connect, send "METHOD path HTTP/1.0\r\nHost: ...\r\n\r\n", read response
}

char* first_http_get(const char* url) {
    return http_via_socket(url, "GET", nullptr);
}

char* first_http_post(const char* url, const char* body) {
    return http_via_socket(url, "POST", body);
}

// --- HTTP Client/Server (dev implementation) ---
#ifndef _WIN32
namespace {

struct HttpResponse {
    int64_t status = 0;
    std::string headers_json;
    std::string body;
};

struct HttpRequest {
    std::string method;
    std::string path;
    std::string params_json;
    std::string query_json;
    std::string headers_json;
    std::string body;
};

using HandlerFn = int64_t(*)(int64_t); // (reqHandle) -> respHandle

static int64_t ptr_to_handle(void* p) {
    return static_cast<int64_t>(reinterpret_cast<intptr_t>(p));
}
static void* handle_to_ptr(int64_t h) {
    return reinterpret_cast<void*>(static_cast<intptr_t>(h));
}

static bool parse_http_url(const std::string& url, std::string& host, int64_t& port, std::string& path) {
    // Very small parser: http://host[:port]/path
    std::string u = url;
    const std::string prefix = "http://";
    if (u.rfind(prefix, 0) == 0) u = u.substr(prefix.size());
    auto slash = u.find('/');
    std::string hostport = (slash == std::string::npos) ? u : u.substr(0, slash);
    path = (slash == std::string::npos) ? "/" : u.substr(slash);
    auto colon = hostport.find(':');
    if (colon == std::string::npos) {
        host = hostport;
        port = 80;
    } else {
        host = hostport.substr(0, colon);
        port = std::strtoll(hostport.substr(colon + 1).c_str(), nullptr, 10);
    }
    return !host.empty() && port > 0;
}

static std::string json_escape(const std::string& s) {
    std::string out;
    out.reserve(s.size() + 8);
    for (char c : s) {
        switch (c) {
        case '\"': out += "\\\""; break;
        case '\\': out += "\\\\"; break;
        case '\n': out += "\\n"; break;
        case '\r': out += "\\r"; break;
        case '\t': out += "\\t"; break;
        default: out += c; break;
        }
    }
    return out;
}

static std::string kv_to_json_object(const std::map<std::string, std::string>& kv) {
    std::string out = "{";
    bool first = true;
    for (const auto& [k, v] : kv) {
        if (!first) out += ",";
        first = false;
        out += "\"" + json_escape(k) + "\":\"" + json_escape(v) + "\"";
    }
    out += "}";
    return out;
}

static std::map<std::string, std::string> parse_query_kv(const std::string& qs) {
    std::map<std::string, std::string> m;
    size_t i = 0;
    while (i < qs.size()) {
        size_t amp = qs.find('&', i);
        std::string pair = qs.substr(i, amp == std::string::npos ? std::string::npos : amp - i);
        size_t eq = pair.find('=');
        std::string k = (eq == std::string::npos) ? pair : pair.substr(0, eq);
        std::string v = (eq == std::string::npos) ? "" : pair.substr(eq + 1);
        if (!k.empty()) m[k] = v;
        if (amp == std::string::npos) break;
        i = amp + 1;
    }
    return m;
}

static void split_path_query(const std::string& full, std::string& path, std::string& query) {
    auto q = full.find('?');
    if (q == std::string::npos) { path = full; query.clear(); return; }
    path = full.substr(0, q);
    query = full.substr(q + 1);
}

static bool route_match(const std::string& route, const std::string& path, std::map<std::string, std::string>& params) {
    // route like /users/:id/books/:bookId
    auto split = [](const std::string& s) {
        std::vector<std::string> parts;
        size_t i = 0;
        while (i < s.size()) {
            while (i < s.size() && s[i] == '/') ++i;
            if (i >= s.size()) break;
            size_t j = s.find('/', i);
            parts.push_back(s.substr(i, j == std::string::npos ? std::string::npos : j - i));
            if (j == std::string::npos) break;
            i = j + 1;
        }
        return parts;
    };
    auto r = split(route);
    auto p = split(path);
    if (r.size() != p.size()) return false;
    for (size_t i = 0; i < r.size(); ++i) {
        const std::string& seg = r[i];
        if (!seg.empty() && seg[0] == ':') {
            params[seg.substr(1)] = p[i];
        } else if (seg != p[i]) {
            return false;
        }
    }
    return true;
}

struct Route {
    std::string method;
    std::string route;
    HandlerFn handler = nullptr;
};

struct HttpServer {
    std::string host;
    int64_t port = 0;
    int listen_fd = -1;
    bool should_close = false;
    std::vector<Route> routes;
};

static bool read_line(int fd, std::string& line) {
    line.clear();
    char c;
    while (true) {
        ssize_t n = recv(fd, &c, 1, 0);
        if (n <= 0) return false;
        if (c == '\r') continue;
        if (c == '\n') break;
        line.push_back(c);
        if (line.size() > 8192) break;
    }
    return true;
}

static bool read_exact(int fd, std::string& out, size_t n) {
    out.clear();
    out.resize(n);
    size_t off = 0;
    while (off < n) {
        ssize_t r = recv(fd, &out[off], n - off, 0);
        if (r <= 0) return false;
        off += static_cast<size_t>(r);
    }
    return true;
}

static void write_all(int fd, const std::string& s) {
    size_t off = 0;
    while (off < s.size()) {
        ssize_t n = send(fd, s.data() + off, s.size() - off, 0);
        if (n <= 0) return;
        off += static_cast<size_t>(n);
    }
}

static std::string status_text(int64_t code) {
    switch (code) {
    case 200: return "OK";
    case 400: return "Bad Request";
    case 404: return "Not Found";
    case 500: return "Internal Server Error";
    default: return "OK";
    }
}

static int create_listen_socket(const std::string& host, int64_t port) {
    int fd = socket(AF_INET, SOCK_STREAM, 0);
    if (fd < 0) return -1;
    int opt = 1;
    setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &opt, sizeof(opt));
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(static_cast<uint16_t>(port));
    addr.sin_addr.s_addr = host.empty() ? htonl(INADDR_ANY) : inet_addr(host.c_str());
    if (bind(fd, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) != 0) { close(fd); return -1; }
    if (listen(fd, 64) != 0) { close(fd); return -1; }
    return fd;
}

static int64_t http_response_create_internal(int64_t status, const char* headers_json, const char* body) {
    auto* r = new HttpResponse();
    r->status = status;
    r->headers_json = headers_json ? headers_json : "{}";
    r->body = body ? body : "";
    return ptr_to_handle(r);
}

static void handle_client(HttpServer* s, int cfd) {
    std::string requestLine;
    if (!read_line(cfd, requestLine)) { close(cfd); return; }
    std::string method, target, version;
    {
        std::istringstream iss(requestLine);
        iss >> method >> target >> version;
    }
    std::map<std::string, std::string> headers;
    while (true) {
        std::string line;
        if (!read_line(cfd, line)) { close(cfd); return; }
        if (line.empty()) break;
        auto colon = line.find(':');
        if (colon != std::string::npos) {
            std::string k = line.substr(0, colon);
            std::string v = line.substr(colon + 1);
            while (!v.empty() && v[0] == ' ') v.erase(v.begin());
            headers[k] = v;
        }
    }
    size_t contentLen = 0;
    if (headers.find("Content-Length") != headers.end()) {
        contentLen = static_cast<size_t>(std::strtoll(headers["Content-Length"].c_str(), nullptr, 10));
    }
    std::string body;
    if (contentLen > 0) {
        if (!read_exact(cfd, body, contentLen)) body.clear();
    }
    std::string path, query;
    split_path_query(target, path, query);
    auto queryKv = parse_query_kv(query);

    Route* matched = nullptr;
    std::map<std::string, std::string> params;
    for (auto& r : s->routes) {
        if (r.method != method) continue;
        std::map<std::string, std::string> tmp;
        if (route_match(r.route, path, tmp)) {
            matched = &r;
            params = std::move(tmp);
            break;
        }
    }

    int64_t respHandle = 0;
    if (matched && matched->handler) {
        auto* req = new HttpRequest();
        req->method = method;
        req->path = path;
        req->params_json = kv_to_json_object(params);
        req->query_json = kv_to_json_object(queryKv);
        req->headers_json = kv_to_json_object(headers);
        req->body = body;
        int64_t reqHandle = ptr_to_handle(req);
        respHandle = matched->handler(reqHandle);
        delete req;
    } else {
        respHandle = http_response_create_internal(404, "{}", "Not Found");
    }

    auto* resp = static_cast<HttpResponse*>(handle_to_ptr(respHandle));
    if (!resp) resp = static_cast<HttpResponse*>(handle_to_ptr(http_response_create_internal(500, "{}", "Internal Server Error")));

    std::string outBody = resp->body;
    std::string out =
        "HTTP/1.1 " + std::to_string(resp->status) + " " + status_text(resp->status) + "\r\n"
        "Content-Type: text/plain\r\n"
        "Content-Length: " + std::to_string(outBody.size()) + "\r\n"
        "Connection: close\r\n"
        "\r\n" + outBody;
    write_all(cfd, out);
    close(cfd);
}

} // namespace
#endif // !_WIN32

int64_t first_http_server_create(const char* host, int64_t port) {
#ifndef _WIN32
    auto* s = new HttpServer();
    s->host = host ? host : "";
    s->port = port;
    return ptr_to_handle(s);
#else
    (void)host; (void)port;
    return 0;
#endif
}

void first_http_server_get(int64_t server, const char* route, int64_t handler_fn_ptr) {
#ifndef _WIN32
    auto* s = static_cast<HttpServer*>(handle_to_ptr(server));
    if (!s || !route) return;
    Route r;
    r.method = "GET";
    r.route = route;
    r.handler = reinterpret_cast<HandlerFn>(static_cast<intptr_t>(handler_fn_ptr));
    s->routes.push_back(std::move(r));
#else
    (void)server; (void)route; (void)handler_fn_ptr;
#endif
}

void first_http_server_post(int64_t server, const char* route, int64_t handler_fn_ptr) {
#ifndef _WIN32
    auto* s = static_cast<HttpServer*>(handle_to_ptr(server));
    if (!s || !route) return;
    Route r;
    r.method = "POST";
    r.route = route;
    r.handler = reinterpret_cast<HandlerFn>(static_cast<intptr_t>(handler_fn_ptr));
    s->routes.push_back(std::move(r));
#else
    (void)server; (void)route; (void)handler_fn_ptr;
#endif
}

void first_http_server_listen(int64_t server) {
#ifndef _WIN32
    auto* s = static_cast<HttpServer*>(handle_to_ptr(server));
    if (!s) return;
    if (s->listen_fd < 0) {
        s->listen_fd = create_listen_socket(s->host, s->port);
    }
    if (s->listen_fd < 0) return;
    while (!s->should_close) {
        int cfd = accept(s->listen_fd, nullptr, nullptr);
        if (cfd < 0) continue;
        handle_client(s, cfd);
    }
#else
    (void)server;
#endif
}

void first_http_server_close(int64_t server) {
#ifndef _WIN32
    auto* s = static_cast<HttpServer*>(handle_to_ptr(server));
    if (!s) return;
    s->should_close = true;
    if (s->listen_fd >= 0) close(s->listen_fd);
#else
    (void)server;
#endif
}

const char* first_http_req_method(int64_t req) {
#ifndef _WIN32
    auto* r = static_cast<HttpRequest*>(handle_to_ptr(req));
    return r ? r->method.c_str() : nullptr;
#else
    (void)req; return nullptr;
#endif
}
const char* first_http_req_path(int64_t req) {
#ifndef _WIN32
    auto* r = static_cast<HttpRequest*>(handle_to_ptr(req));
    return r ? r->path.c_str() : nullptr;
#else
    (void)req; return nullptr;
#endif
}
const char* first_http_req_params_json(int64_t req) {
#ifndef _WIN32
    auto* r = static_cast<HttpRequest*>(handle_to_ptr(req));
    return r ? r->params_json.c_str() : nullptr;
#else
    (void)req; return nullptr;
#endif
}
const char* first_http_req_query_json(int64_t req) {
#ifndef _WIN32
    auto* r = static_cast<HttpRequest*>(handle_to_ptr(req));
    return r ? r->query_json.c_str() : nullptr;
#else
    (void)req; return nullptr;
#endif
}
const char* first_http_req_headers_json(int64_t req) {
#ifndef _WIN32
    auto* r = static_cast<HttpRequest*>(handle_to_ptr(req));
    return r ? r->headers_json.c_str() : nullptr;
#else
    (void)req; return nullptr;
#endif
}
const char* first_http_req_body(int64_t req) {
#ifndef _WIN32
    auto* r = static_cast<HttpRequest*>(handle_to_ptr(req));
    return r ? r->body.c_str() : nullptr;
#else
    (void)req; return nullptr;
#endif
}

int64_t first_http_response_create(int64_t status, const char* headers_json, const char* body) {
#ifndef _WIN32
    return http_response_create_internal(status, headers_json, body);
#else
    (void)status; (void)headers_json; (void)body;
    return 0;
#endif
}
int64_t first_http_resp_status(int64_t resp) {
#ifndef _WIN32
    auto* r = static_cast<HttpResponse*>(handle_to_ptr(resp));
    return r ? r->status : 0;
#else
    (void)resp; return 0;
#endif
}
const char* first_http_resp_headers_json(int64_t resp) {
#ifndef _WIN32
    auto* r = static_cast<HttpResponse*>(handle_to_ptr(resp));
    return r ? r->headers_json.c_str() : nullptr;
#else
    (void)resp; return nullptr;
#endif
}
const char* first_http_resp_body(int64_t resp) {
#ifndef _WIN32
    auto* r = static_cast<HttpResponse*>(handle_to_ptr(resp));
    return r ? r->body.c_str() : nullptr;
#else
    (void)resp; return nullptr;
#endif
}

int64_t first_http_request(const char* method,
                           const char* url,
                           const char* path_params_json,
                           const char* query_json,
                           const char* headers_json,
                           const char* body) {
#ifndef _WIN32
    (void)path_params_json;
    (void)headers_json;
    // Minimal generic client: supports http://host[:port]/path and sends body for POST.
    if (!method || !url) return 0;
    std::string host, path;
    int64_t port = 80;
    if (!parse_http_url(url, host, port, path)) return 0;
    // Append query_json as raw query string if provided and not "{}"
    if (query_json && std::strcmp(query_json, "{}") != 0) {
        // Expect query_json already URL-encoded key/values is out-of-scope for now.
        // For dev use: allow passing "?a=b" literal via query_json by convention.
        if (query_json[0] == '?') path += query_json;
    }
    int64_t fd = first_socket_connect(host.c_str(), port);
    if (fd < 0) return 0;
    std::string b = body ? body : "";
    std::string req =
        std::string(method) + " " + path + " HTTP/1.1\r\n" +
        "Host: " + host + "\r\n" +
        "Connection: close\r\n";
    if (!b.empty()) {
        req += "Content-Length: " + std::to_string(b.size()) + "\r\n";
        req += "Content-Type: text/plain\r\n";
    }
    req += "\r\n";
    req += b;
    write_all(static_cast<int>(fd), req);
    // Read entire response (best-effort)
    std::string resp;
    char buf[4096];
    while (true) {
        ssize_t n = recv(static_cast<int>(fd), buf, sizeof(buf), 0);
        if (n <= 0) break;
        resp.append(buf, buf + n);
    }
    first_socket_close(fd);
    // Very small parsing: status line + body after \r\n\r\n
    int64_t status = 200;
    auto sp = resp.find(' ');
    if (sp != std::string::npos && resp.rfind("HTTP/", 0) == 0) {
        auto sp2 = resp.find(' ', sp + 1);
        status = std::strtoll(resp.substr(sp + 1, sp2 - sp - 1).c_str(), nullptr, 10);
    }
    std::string bodyOut;
    auto sep = resp.find("\r\n\r\n");
    if (sep != std::string::npos) bodyOut = resp.substr(sep + 4);
    return http_response_create_internal(status, "{}", bodyOut.c_str());
#else
    (void)method; (void)url; (void)path_params_json; (void)query_json; (void)headers_json; (void)body;
    return 0;
#endif
}

// --- JSON (minimal: prettify = indent; stringify = trivial) ---
char* first_json_prettify(const char* json_str) {
    if (!json_str) return nullptr;
    std::string s;
    int depth = 0;
    bool after_value = false;
    for (const char* p = json_str; *p; ++p) {
        char c = *p;
        if (c == '{' || c == '[') {
            if (after_value) s += '\n';
            s += std::string(2 * depth, ' ') + c + '\n';
            depth++;
            after_value = false;
        } else if (c == '}' || c == ']') {
            depth--;
            s += '\n' + std::string(2 * depth, ' ') + c;
            after_value = true;
        } else if (c == ',') {
            s += ",\n";
            after_value = false;
        } else if (c == ':') {
            s += ": ";
            after_value = false;
        } else if (c != ' ' && c != '\n' && c != '\r' && c != '\t') {
            s += c;
            after_value = true;
        }
    }
    return strdup_heap(s.c_str());
}

char* first_json_stringify_int(int64_t n) {
    return first_int_to_string(n);
}

char* first_json_stringify_float(double x) {
    return first_float_to_string(x);
}

char* first_json_stringify_string(const char* s) {
    if (!s) return strdup_heap("\"\"");
    std::string out = "\"";
    for (; *s; ++s) {
        if (*s == '"') out += "\\\"";
        else if (*s == '\\') out += "\\\\";
        else if (*s == '\n') out += "\\n";
        else if (*s == '\r') out += "\\r";
        else if (*s == '\t') out += "\\t";
        else out += *s;
    }
    out += '"';
    return strdup_heap(out.c_str());
}

// --- ArrayBuf: layout [int64_t length][uint8_t data[]] ---
static int64_t* arraybuf_len_ptr(void* buf) {
    return static_cast<int64_t*>(buf);
}
static uint8_t* arraybuf_data_ptr(void* buf) {
    return buf ? static_cast<uint8_t*>(buf) + sizeof(int64_t) : nullptr;
}

void* first_arraybuf_alloc(int64_t len) {
    if (len < 0) len = 0;
    size_t n = static_cast<size_t>(len) + sizeof(int64_t);
    void* p = first_alloc(n);
    if (!p) return nullptr;
    *arraybuf_len_ptr(p) = len;
    std::memset(arraybuf_data_ptr(p), 0, static_cast<size_t>(len));
    return p;
}

int64_t first_arraybuf_length(void* buf) {
    if (!buf) return 0;
    return *arraybuf_len_ptr(buf);
}

int64_t first_arraybuf_get(void* buf, int64_t i) {
    if (!buf || i < 0) return 0;
    int64_t len = *arraybuf_len_ptr(buf);
    if (i >= len) return 0;
    return static_cast<int64_t>(arraybuf_data_ptr(buf)[i]);
}

void first_arraybuf_set(void* buf, int64_t i, int64_t v) {
    if (!buf || i < 0) return;
    int64_t len = *arraybuf_len_ptr(buf);
    if (i >= len) return;
    arraybuf_data_ptr(buf)[i] = static_cast<uint8_t>(v & 0xFF);
}

void* first_read_file_bytes(const char* path) {
    if (!path) return first_arraybuf_alloc(0);
    std::ifstream f(path, std::ios::binary | std::ios::ate);
    if (!f.is_open()) return first_arraybuf_alloc(0);
    std::streamsize size = f.tellg();
    f.seekg(0, std::ios::beg);
    if (size <= 0) return first_arraybuf_alloc(0);
    void* p = first_arraybuf_alloc(static_cast<int64_t>(size));
    if (!p) return first_arraybuf_alloc(0);
    if (!f.read(reinterpret_cast<char*>(arraybuf_data_ptr(p)), size)) {
        *arraybuf_len_ptr(p) = 0;
        return p;
    }
    return p;
}

void first_write_file_bytes(const char* path, void* buf) {
    if (!path || !buf) return;
    int64_t len = *arraybuf_len_ptr(buf);
    if (len <= 0) return;
    std::ofstream f(path, std::ios::binary);
    if (f.is_open())
        f.write(static_cast<const char*>(static_cast<const void*>(arraybuf_data_ptr(buf))), static_cast<std::streamsize>(len));
}

// --- Base64 ---
extern "C++" {
namespace {
static const char kBase64Chars[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

std::string base64_encode(const uint8_t* data, size_t len) {
    std::string out;
    out.reserve(((len + 2) / 3) * 4);
    for (size_t i = 0; i < len; i += 3) {
        uint32_t n = static_cast<uint32_t>(data[i]) << 16;
        if (i + 1 < len) n |= static_cast<uint32_t>(data[i + 1]) << 8;
        if (i + 2 < len) n |= data[i + 2];
        out += kBase64Chars[(n >> 18) & 63];
        out += kBase64Chars[(n >> 12) & 63];
        out += (i + 1 < len) ? kBase64Chars[(n >> 6) & 63] : '=';
        out += (i + 2 < len) ? kBase64Chars[n & 63] : '=';
    }
    return out;
}

int base64_decode_char(char c) {
    if (c >= 'A' && c <= 'Z') return c - 'A';
    if (c >= 'a' && c <= 'z') return c - 'a' + 26;
    if (c >= '0' && c <= '9') return c - '0' + 52;
    if (c == '+') return 62;
    if (c == '/') return 63;
    return -1;
}

std::vector<uint8_t> base64_decode(const char* s) {
    std::vector<uint8_t> out;
    if (!s) return out;
    size_t n = std::strlen(s);
    for (size_t i = 0; i + 4 <= n; i += 4) {
        int a = base64_decode_char(s[i]);
        int b = base64_decode_char(s[i + 1]);
        if (a < 0 || b < 0) break;
        out.push_back(static_cast<uint8_t>((a << 2) | (b >> 4)));
        if (s[i + 2] == '=') break;
        int c = base64_decode_char(s[i + 2]);
        if (c < 0) break;
        out.push_back(static_cast<uint8_t>(((b & 15) << 4) | (c >> 2)));
        if (s[i + 3] == '=') break;
        int d = base64_decode_char(s[i + 3]);
        if (d < 0) break;
        out.push_back(static_cast<uint8_t>(((c & 3) << 6) | d));
    }
    return out;
}
} // namespace
} // extern "C++"

char* first_base64_encode(void* buf) {
    if (!buf) return strdup_heap("");
    int64_t len = *arraybuf_len_ptr(buf);
    if (len <= 0) return strdup_heap("");
    std::string s = base64_encode(arraybuf_data_ptr(buf), static_cast<size_t>(len));
    return strdup_heap(s.c_str());
}

void* first_base64_decode(const char* s) {
    std::vector<uint8_t> data = base64_decode(s);
    if (data.empty()) return first_arraybuf_alloc(0);
    void* p = first_arraybuf_alloc(static_cast<int64_t>(data.size()));
    if (!p) return first_arraybuf_alloc(0);
    std::memcpy(arraybuf_data_ptr(p), data.data(), data.size());
    return p;
}

char* first_arraybuf_to_string(void* buf) {
    int64_t len = first_arraybuf_length(buf);
    std::string s = "<ArrayBuf length=" + std::to_string(len) + ">";
    return strdup_heap(s.c_str());
}

// --- SHA-256 (self-contained, no external deps) ---
extern "C++" {
namespace {

static const uint32_t SHA256_K[64] = {
    0x428a2f98,0x71374491,0xb5c0fbcf,0xe9b5dba5,0x3956c25b,0x59f111f1,0x923f82a4,0xab1c5ed5,
    0xd807aa98,0x12835b01,0x243185be,0x550c7dc3,0x72be5d74,0x80deb1fe,0x9bdc06a7,0xc19bf174,
    0xe49b69c1,0xefbe4786,0x0fc19dc6,0x240ca1cc,0x2de92c6f,0x4a7484aa,0x5cb0a9dc,0x76f988da,
    0x983e5152,0xa831c66d,0xb00327c8,0xbf597fc7,0xc6e00bf3,0xd5a79147,0x06ca6351,0x14292967,
    0x27b70a85,0x2e1b2138,0x4d2c6dfc,0x53380d13,0x650a7354,0x766a0abb,0x81c2c92e,0x92722c85,
    0xa2bfe8a1,0xa81a664b,0xc24b8b70,0xc76c51a3,0xd192e819,0xd6990624,0xf40e3585,0x106aa070,
    0x19a4c116,0x1e376c08,0x2748774c,0x34b0bcb5,0x391c0cb3,0x4ed8aa4a,0x5b9cca4f,0x682e6ff3,
    0x748f82ee,0x78a5636f,0x84c87814,0x8cc70208,0x90befffa,0xa4506ceb,0xbef9a3f7,0xc67178f2
};

static inline uint32_t rotr32(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }

std::string sha256_hex(const uint8_t* data, size_t len) {
    uint32_t h[8] = {
        0x6a09e667,0xbb67ae85,0x3c6ef372,0xa54ff53a,
        0x510e527f,0x9b05688c,0x1f83d9ab,0x5be0cd19
    };
    // pre-processing: padding
    size_t total = ((len + 8) / 64 + 1) * 64;
    std::vector<uint8_t> msg(total, 0);
    std::memcpy(msg.data(), data, len);
    msg[len] = 0x80;
    uint64_t bitlen = static_cast<uint64_t>(len) * 8;
    for (int i = 0; i < 8; ++i)
        msg[total - 1 - i] = static_cast<uint8_t>(bitlen >> (8 * i));
    // process each 64-byte chunk
    for (size_t chunk = 0; chunk < total; chunk += 64) {
        uint32_t w[64];
        for (int i = 0; i < 16; ++i) {
            const uint8_t* b = msg.data() + chunk + i * 4;
            w[i] = (uint32_t(b[0]) << 24) | (uint32_t(b[1]) << 16) | (uint32_t(b[2]) << 8) | b[3];
        }
        for (int i = 16; i < 64; ++i) {
            uint32_t s0 = rotr32(w[i-15],7)^rotr32(w[i-15],18)^(w[i-15]>>3);
            uint32_t s1 = rotr32(w[i-2],17)^rotr32(w[i-2],19)^(w[i-2]>>10);
            w[i] = w[i-16] + s0 + w[i-7] + s1;
        }
        uint32_t a=h[0],b=h[1],c=h[2],d=h[3],e=h[4],f=h[5],g=h[6],hh=h[7];
        for (int i = 0; i < 64; ++i) {
            uint32_t S1 = rotr32(e,6)^rotr32(e,11)^rotr32(e,25);
            uint32_t ch = (e&f)^(~e&g);
            uint32_t t1 = hh + S1 + ch + SHA256_K[i] + w[i];
            uint32_t S0 = rotr32(a,2)^rotr32(a,13)^rotr32(a,22);
            uint32_t maj = (a&b)^(a&c)^(b&c);
            uint32_t t2 = S0 + maj;
            hh=g; g=f; f=e; e=d+t1; d=c; c=b; b=a; a=t1+t2;
        }
        h[0]+=a; h[1]+=b; h[2]+=c; h[3]+=d; h[4]+=e; h[5]+=f; h[6]+=g; h[7]+=hh;
    }
    char hex[65]; hex[64] = 0;
    for (int i = 0; i < 8; ++i)
        std::snprintf(hex + i*8, 9, "%08x", h[i]);
    return std::string(hex);
}
} // namespace
} // extern "C++"

char* first_sha256(const char* s) {
    if (!s) return strdup_heap("");
    std::string result = sha256_hex(reinterpret_cast<const uint8_t*>(s), std::strlen(s));
    return strdup_heap(result.c_str());
}

char* first_base64_encode_str(const char* s) {
    if (!s) return strdup_heap("");
    size_t len = std::strlen(s);
    std::string result = base64_encode(reinterpret_cast<const uint8_t*>(s), len);
    return strdup_heap(result.c_str());
}

char* first_base64_decode_str(const char* s) {
    if (!s) return strdup_heap("");
    std::vector<uint8_t> data = base64_decode(s);
    if (data.empty()) return strdup_heap("");
    std::string result(data.begin(), data.end());
    return strdup_heap(result.c_str());
}

// ── OS error ──────────────────────────────────────────────────────────────────
// Use a plain char[] (trivial type) so thread-local init does not require pthread.
static constexpr int kOsErrBuf = 256;
#ifndef _WIN32
static thread_local char g_last_os_error[kOsErrBuf] = {};
static void set_os_error_from_errno() {
    const char* msg = std::strerror(errno);
    std::strncpy(g_last_os_error, msg ? msg : "unknown error", kOsErrBuf - 1);
    g_last_os_error[kOsErrBuf - 1] = '\0';
}
#endif

const char* first_last_os_error() {
#ifndef _WIN32
    return strdup_heap(g_last_os_error);
#else
    return strdup_heap("not supported on Windows");
#endif
}

// ── Path string functions (pure, no syscalls) ─────────────────────────────────

const char* first_path_basename(const char* path) {
    if (!path || !*path) return strdup_heap(".");
    std::string p(path);
    // Strip trailing slashes
    while (p.size() > 1 && p.back() == '/') p.pop_back();
    auto pos = p.rfind('/');
    if (pos == std::string::npos) return strdup_heap(p.c_str());
    return strdup_heap(p.substr(pos + 1).c_str());
}

const char* first_path_dirname(const char* path) {
    if (!path || !*path) return strdup_heap(".");
    std::string p(path);
    while (p.size() > 1 && p.back() == '/') p.pop_back();
    auto pos = p.rfind('/');
    if (pos == std::string::npos) return strdup_heap(".");
    if (pos == 0) return strdup_heap("/");
    return strdup_heap(p.substr(0, pos).c_str());
}

const char* first_path_extension(const char* path) {
    if (!path) return strdup_heap("");
    const char* base = std::strrchr(path, '/');
    base = base ? base + 1 : path;
    const char* dot = std::strrchr(base, '.');
    if (!dot || dot == base) return strdup_heap("");
    return strdup_heap(dot + 1);
}

const char* first_path_stem(const char* path) {
    if (!path) return strdup_heap("");
    const char* base = std::strrchr(path, '/');
    base = base ? base + 1 : path;
    const char* dot = std::strrchr(base, '.');
    if (!dot || dot == base) return strdup_heap(base);
    return strdup_heap(std::string(base, static_cast<size_t>(dot - base)).c_str());
}

int64_t first_path_is_absolute(const char* path) {
    return (path && path[0] == '/') ? 1 : 0;
}

const char* first_path_join(const void* parts) {
    if (!parts) return strdup_heap("");
    int64_t n = first_array_len_from_ptr(parts);
    const char* const* arr = reinterpret_cast<const char* const*>(parts);
    std::string result;
    for (int64_t i = 0; i < n; ++i) {
        if (!arr[i]) continue;
        std::string seg(arr[i]);
        if (result.empty()) {
            result = seg;
        } else {
            if (result.back() != '/') result += '/';
            // Strip leading / from subsequent segments
            size_t start = 0;
            while (start < seg.size() && seg[start] == '/') ++start;
            result += seg.substr(start);
        }
    }
    return strdup_heap(result.c_str());
}

const char* first_path_normalize(const char* path) {
    if (!path) return strdup_heap(".");
    bool absolute = (path[0] == '/');
    std::string s(path);
    std::vector<std::string> parts;
    size_t i = 0;
    while (i < s.size()) {
        while (i < s.size() && s[i] == '/') ++i;
        if (i >= s.size()) break;
        size_t j = s.find('/', i);
        std::string seg = (j == std::string::npos) ? s.substr(i) : s.substr(i, j - i);
        i = (j == std::string::npos) ? s.size() : j + 1;
        if (seg == "." || seg.empty()) continue;
        if (seg == "..") {
            if (!parts.empty()) parts.pop_back();
        } else {
            parts.push_back(seg);
        }
    }
    std::string result = absolute ? "/" : "";
    for (size_t k = 0; k < parts.size(); ++k) {
        if (k > 0) result += '/';
        result += parts[k];
    }
    if (result.empty()) result = ".";
    return strdup_heap(result.c_str());
}

// ── Filesystem interactions ───────────────────────────────────────────────────

const char* first_getcwd() {
#ifndef _WIN32
    char buf[4096];
    if (::getcwd(buf, sizeof(buf))) return strdup_heap(buf);
    set_os_error_from_errno();
    return strdup_heap("");
#else
    return strdup_heap("");
#endif
}

int64_t first_chdir(const char* path) {
#ifndef _WIN32
    if (!path) return 0;
    if (::chdir(path) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)path; return 0;
#endif
}

int64_t first_mkdir_p(const char* path) {
#ifndef _WIN32
    if (!path || !*path) return 0;
    std::string s(path);
    for (size_t i = 1; i <= s.size(); ++i) {
        if (i == s.size() || s[i] == '/') {
            std::string sub = s.substr(0, i);
            if (::mkdir(sub.c_str(), 0755) != 0 && errno != EEXIST) {
                set_os_error_from_errno();
                return 0;
            }
        }
    }
    return 1;
#else
    (void)path; return 0;
#endif
}

int64_t first_rmdir_path(const char* path) {
#ifndef _WIN32
    if (!path) return 0;
    if (::rmdir(path) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)path; return 0;
#endif
}

#ifndef _WIN32
static int rmdir_all_cb(const char* fpath, const struct stat*, int typeflag, struct FTW*) {
    if (typeflag == FTW_F || typeflag == FTW_SL || typeflag == FTW_SLN)
        return ::unlink(fpath);
    return ::rmdir(fpath);
}
#endif

int64_t first_rmdir_all(const char* path) {
#ifndef _WIN32
    if (!path) return 0;
    if (::nftw(path, rmdir_all_cb, 64, FTW_DEPTH | FTW_PHYS) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)path; return 0;
#endif
}

#ifndef _WIN32
static void walk_dir_recursive(const std::string& root, const std::string& rel,
                               int depth, int max_depth,
                               std::vector<std::string>& out) {
    if (max_depth >= 0 && depth > max_depth) return;
    std::string full = root + (rel.empty() ? "" : "/" + rel);
    DIR* dir = ::opendir(full.c_str());
    if (!dir) return;
    struct dirent* entry;
    while ((entry = ::readdir(dir)) != nullptr) {
        std::string name(entry->d_name);
        if (name == "." || name == "..") continue;
        std::string child_rel = rel.empty() ? name : rel + "/" + name;
        std::string child_full = root + "/" + child_rel;
        out.push_back(child_full);
        struct stat st{};
        if (::lstat(child_full.c_str(), &st) == 0 && S_ISDIR(st.st_mode)) {
            walk_dir_recursive(root, child_rel, depth + 1, max_depth, out);
        }
    }
    ::closedir(dir);
}
#endif

void* first_walk_dir(const char* path) {
#ifndef _WIN32
    if (!path) return first_array_alloc_with_len(0, sizeof(char*));
    std::vector<std::string> files;
    walk_dir_recursive(std::string(path), "", 0, -1, files);
    int64_t n = static_cast<int64_t>(files.size());
    char* out = first_array_alloc_with_len(n, sizeof(char*));
    if (!out) return first_array_alloc_with_len(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i) arr[i] = strdup_heap(files[static_cast<size_t>(i)].c_str());
    return out;
#else
    (void)path;
    return first_array_alloc_with_len(0, sizeof(char*));
#endif
}

void* first_walk_dir_depth(const char* path, int64_t max_depth) {
#ifndef _WIN32
    if (!path) return first_array_alloc_with_len(0, sizeof(char*));
    std::vector<std::string> files;
    walk_dir_recursive(std::string(path), "", 0, static_cast<int>(max_depth), files);
    int64_t n = static_cast<int64_t>(files.size());
    char* out = first_array_alloc_with_len(n, sizeof(char*));
    if (!out) return first_array_alloc_with_len(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i) arr[i] = strdup_heap(files[static_cast<size_t>(i)].c_str());
    return out;
#else
    (void)path; (void)max_depth;
    return first_array_alloc_with_len(0, sizeof(char*));
#endif
}

int64_t first_rename_path(const char* src, const char* dst) {
    if (!src || !dst) return 0;
    if (std::rename(src, dst) == 0) return 1;
#ifndef _WIN32
    set_os_error_from_errno();
#endif
    return 0;
}

int64_t first_copy_file(const char* src, const char* dst) {
    if (!src || !dst) return 0;
    std::ifstream in(src, std::ios::binary);
    if (!in.is_open()) {
#ifndef _WIN32
        set_os_error_from_errno();
#endif
        return 0;
    }
    std::ofstream out(dst, std::ios::binary);
    if (!out.is_open()) {
#ifndef _WIN32
        set_os_error_from_errno();
#endif
        return 0;
    }
    out << in.rdbuf();
    return (out.good() && in.good()) ? 1 : 0;
}

int64_t first_symlink_create(const char* target, const char* link) {
#ifndef _WIN32
    if (!target || !link) return 0;
    if (::symlink(target, link) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)target; (void)link; return 0;
#endif
}

const char* first_readlink_path(const char* path) {
#ifndef _WIN32
    if (!path) return strdup_heap("");
    char buf[4096];
    ssize_t n = ::readlink(path, buf, sizeof(buf) - 1);
    if (n < 0) { set_os_error_from_errno(); return strdup_heap(""); }
    buf[n] = '\0';
    return strdup_heap(buf);
#else
    (void)path; return strdup_heap("");
#endif
}

int64_t first_truncate_file(const char* path, int64_t size) {
#ifndef _WIN32
    if (!path) return 0;
    if (::truncate(path, static_cast<off_t>(size)) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)path; (void)size; return 0;
#endif
}

const char* first_realpath_resolve(const char* path) {
#ifndef _WIN32
    if (!path) return strdup_heap("");
    char resolved[4096];
    if (::realpath(path, resolved)) return strdup_heap(resolved);
    set_os_error_from_errno();
    return strdup_heap("");
#else
    (void)path; return strdup_heap("");
#endif
}

// ── FileInfo ──────────────────────────────────────────────────────────────────

struct FirstFileInfo {
    int64_t size;
    int64_t is_file;
    int64_t is_dir;
    int64_t is_symlink;
    int64_t permissions;
    int64_t modified_at;
    int64_t accessed_at;
};

static int64_t make_fileinfo(const struct stat& st, bool is_lstat_symlink) {
#ifndef _WIN32
    auto* fi = static_cast<FirstFileInfo*>(first_alloc(sizeof(FirstFileInfo)));
    fi->size        = static_cast<int64_t>(st.st_size);
    fi->is_file     = S_ISREG(st.st_mode) ? 1 : 0;
    fi->is_dir      = S_ISDIR(st.st_mode) ? 1 : 0;
    fi->is_symlink  = is_lstat_symlink ? (S_ISLNK(st.st_mode) ? 1 : 0) : 0;
    fi->permissions = static_cast<int64_t>(st.st_mode & 0777);
    fi->modified_at = static_cast<int64_t>(st.st_mtime);
    fi->accessed_at = static_cast<int64_t>(st.st_atime);
    return reinterpret_cast<int64_t>(fi);
#else
    (void)st; (void)is_lstat_symlink; return 0;
#endif
}

int64_t first_stat_file(const char* path) {
#ifndef _WIN32
    if (!path) return 0;
    struct stat st{};
    if (::stat(path, &st) != 0) { set_os_error_from_errno(); return 0; }
    return make_fileinfo(st, false);
#else
    (void)path; return 0;
#endif
}

int64_t first_lstat_file(const char* path) {
#ifndef _WIN32
    if (!path) return 0;
    struct stat st{};
    if (::lstat(path, &st) != 0) { set_os_error_from_errno(); return 0; }
    return make_fileinfo(st, true);
#else
    (void)path; return 0;
#endif
}

static const FirstFileInfo* fi_from_handle(int64_t h) {
    return reinterpret_cast<const FirstFileInfo*>(static_cast<intptr_t>(h));
}

int64_t first_fileinfo_size(int64_t h)        { auto* fi = fi_from_handle(h); return fi ? fi->size : 0; }
int64_t first_fileinfo_is_file(int64_t h)     { auto* fi = fi_from_handle(h); return fi ? fi->is_file : 0; }
int64_t first_fileinfo_is_dir(int64_t h)      { auto* fi = fi_from_handle(h); return fi ? fi->is_dir : 0; }
int64_t first_fileinfo_is_symlink(int64_t h)  { auto* fi = fi_from_handle(h); return fi ? fi->is_symlink : 0; }
int64_t first_fileinfo_permissions(int64_t h) { auto* fi = fi_from_handle(h); return fi ? fi->permissions : 0; }
int64_t first_fileinfo_modified_at(int64_t h) { auto* fi = fi_from_handle(h); return fi ? fi->modified_at : 0; }
int64_t first_fileinfo_accessed_at(int64_t h) { auto* fi = fi_from_handle(h); return fi ? fi->accessed_at : 0; }

// ── Access and permissions ────────────────────────────────────────────────────

int64_t first_is_readable(const char* path) {
#ifndef _WIN32
    return (path && ::access(path, F_OK | R_OK) == 0) ? 1 : 0;
#else
    (void)path; return 0;
#endif
}

int64_t first_is_writable(const char* path) {
#ifndef _WIN32
    return (path && ::access(path, W_OK) == 0) ? 1 : 0;
#else
    (void)path; return 0;
#endif
}

int64_t first_is_executable(const char* path) {
#ifndef _WIN32
    return (path && ::access(path, X_OK) == 0) ? 1 : 0;
#else
    (void)path; return 0;
#endif
}

int64_t first_chmod_file(const char* path, int64_t mode) {
#ifndef _WIN32
    if (!path) return 0;
    if (::chmod(path, static_cast<mode_t>(mode)) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)path; (void)mode; return 0;
#endif
}

// ── Temp files ────────────────────────────────────────────────────────────────

const char* first_mkstemp_file(const char* prefix) {
#ifndef _WIN32
    if (!prefix) prefix = "tmp";
    const char* tmpdir = std::getenv("TMPDIR");
    if (!tmpdir || !*tmpdir) tmpdir = "/tmp";
    std::string tmpl = std::string(tmpdir) + "/" + prefix + "XXXXXX";
    std::vector<char> buf(tmpl.begin(), tmpl.end());
    buf.push_back('\0');
    int fd = ::mkstemp(buf.data());
    if (fd < 0) { set_os_error_from_errno(); return strdup_heap(""); }
    ::close(fd);
    return strdup_heap(buf.data());
#else
    (void)prefix; return strdup_heap("");
#endif
}

const char* first_mkdtemp_dir(const char* prefix) {
#ifndef _WIN32
    if (!prefix) prefix = "tmp";
    const char* tmpdir = std::getenv("TMPDIR");
    if (!tmpdir || !*tmpdir) tmpdir = "/tmp";
    std::string tmpl = std::string(tmpdir) + "/" + prefix + "XXXXXX";
    std::vector<char> buf(tmpl.begin(), tmpl.end());
    buf.push_back('\0');
    if (!::mkdtemp(buf.data())) { set_os_error_from_errno(); return strdup_heap(""); }
    return strdup_heap(buf.data());
#else
    (void)prefix; return strdup_heap("");
#endif
}

// ── Glob ─────────────────────────────────────────────────────────────────────

void* first_glob_matches(const char* pattern) {
#ifndef _WIN32
    if (!pattern) return first_array_alloc_with_len(0, sizeof(char*));
    glob_t g{};
    int rc = ::glob(pattern, GLOB_TILDE | GLOB_BRACE, nullptr, &g);
    if (rc != 0) {
        ::globfree(&g);
        return first_array_alloc_with_len(0, sizeof(char*));
    }
    int64_t n = static_cast<int64_t>(g.gl_pathc);
    char* out = first_array_alloc_with_len(n, sizeof(char*));
    if (!out) { ::globfree(&g); return first_array_alloc_with_len(0, sizeof(char*)); }
    char** arr = reinterpret_cast<char**>(out);
    for (int64_t i = 0; i < n; ++i) arr[i] = strdup_heap(g.gl_pathv[i]);
    ::globfree(&g);
    return out;
#else
    (void)pattern;
    return first_array_alloc_with_len(0, sizeof(char*));
#endif
}

// ── OS env additions ──────────────────────────────────────────────────────────

int64_t first_set_env(const char* key, const char* val) {
#ifndef _WIN32
    if (!key || !val) return 0;
    if (::setenv(key, val, 1) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)key; (void)val; return 0;
#endif
}

int64_t first_unset_env(const char* key) {
#ifndef _WIN32
    if (!key) return 0;
    if (::unsetenv(key) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)key; return 0;
#endif
}

const char* first_home_dir() {
    const char* home = std::getenv("HOME");
    return strdup_heap(home ? home : "");
}

// ── Net additions ─────────────────────────────────────────────────────────────

#ifndef _WIN32
static std::string net_addr_to_string(const sockaddr_storage& ss) {
    char buf[INET6_ADDRSTRLEN];
    if (ss.ss_family == AF_INET) {
        const auto* s4 = reinterpret_cast<const sockaddr_in*>(&ss);
        ::inet_ntop(AF_INET, &s4->sin_addr, buf, sizeof(buf));
        return std::string(buf) + ":" + std::to_string(ntohs(s4->sin_port));
    } else if (ss.ss_family == AF_INET6) {
        const auto* s6 = reinterpret_cast<const sockaddr_in6*>(&ss);
        ::inet_ntop(AF_INET6, &s6->sin6_addr, buf, sizeof(buf));
        return std::string("[") + buf + "]:" + std::to_string(ntohs(s6->sin6_port));
    }
    return "";
}
#endif

const char* first_net_hostname() {
#ifndef _WIN32
    char buf[256];
    if (::gethostname(buf, sizeof(buf)) == 0) return strdup_heap(buf);
    set_os_error_from_errno();
    return strdup_heap("");
#else
    return strdup_heap("");
#endif
}

const char* first_net_resolve_dns(const char* host) {
#ifndef _WIN32
    if (!host) return strdup_heap("");
    struct addrinfo hints{}, *res = nullptr;
    hints.ai_family = AF_UNSPEC;
    hints.ai_socktype = SOCK_STREAM;
    int rc = ::getaddrinfo(host, nullptr, &hints, &res);
    if (rc != 0 || !res) return strdup_heap("");
    char ipbuf[INET6_ADDRSTRLEN];
    const void* addr = nullptr;
    if (res->ai_family == AF_INET)
        addr = &reinterpret_cast<sockaddr_in*>(res->ai_addr)->sin_addr;
    else
        addr = &reinterpret_cast<sockaddr_in6*>(res->ai_addr)->sin6_addr;
    ::inet_ntop(res->ai_family, addr, ipbuf, sizeof(ipbuf));
    ::freeaddrinfo(res);
    return strdup_heap(ipbuf);
#else
    (void)host; return strdup_heap("");
#endif
}

int64_t first_net_set_timeout(int64_t fd, int64_t ms) {
#ifndef _WIN32
    if (fd < 0) return 0;
    struct timeval tv;
    tv.tv_sec = static_cast<time_t>(ms / 1000);
    tv.tv_usec = static_cast<suseconds_t>((ms % 1000) * 1000);
    if (::setsockopt(static_cast<int>(fd), SOL_SOCKET, SO_RCVTIMEO, &tv, sizeof(tv)) != 0) {
        set_os_error_from_errno(); return 0;
    }
    if (::setsockopt(static_cast<int>(fd), SOL_SOCKET, SO_SNDTIMEO, &tv, sizeof(tv)) != 0) {
        set_os_error_from_errno(); return 0;
    }
    return 1;
#else
    (void)fd; (void)ms; return 0;
#endif
}

int64_t first_net_send_all(int64_t fd, const char* data) {
#ifndef _WIN32
    if (fd < 0 || !data) return -1;
    size_t total = std::strlen(data);
    size_t sent = 0;
    while (sent < total) {
        ssize_t n = ::send(static_cast<int>(fd), data + sent, total - sent, 0);
        if (n < 0) { set_os_error_from_errno(); return -1; }
        sent += static_cast<size_t>(n);
    }
    return static_cast<int64_t>(sent);
#else
    (void)fd; (void)data; return -1;
#endif
}

int64_t first_net_set_nodelay(int64_t fd) {
#ifndef _WIN32
    if (fd < 0) return 0;
    int flag = 1;
    if (::setsockopt(static_cast<int>(fd), IPPROTO_TCP, TCP_NODELAY, &flag, sizeof(flag)) == 0) return 1;
    set_os_error_from_errno();
    return 0;
#else
    (void)fd; return 0;
#endif
}

const char* first_net_local_addr(int64_t fd) {
#ifndef _WIN32
    if (fd < 0) return strdup_heap("");
    sockaddr_storage ss{};
    socklen_t len = sizeof(ss);
    if (::getsockname(static_cast<int>(fd), reinterpret_cast<sockaddr*>(&ss), &len) != 0) {
        set_os_error_from_errno(); return strdup_heap("");
    }
    return strdup_heap(net_addr_to_string(ss).c_str());
#else
    (void)fd; return strdup_heap("");
#endif
}

const char* first_net_peer_addr(int64_t fd) {
#ifndef _WIN32
    if (fd < 0) return strdup_heap("");
    sockaddr_storage ss{};
    socklen_t len = sizeof(ss);
    if (::getpeername(static_cast<int>(fd), reinterpret_cast<sockaddr*>(&ss), &len) != 0) {
        set_os_error_from_errno(); return strdup_heap("");
    }
    return strdup_heap(net_addr_to_string(ss).c_str());
#else
    (void)fd; return strdup_heap("");
#endif
}

int64_t first_net_udp_bind(const char* host, int64_t port) {
#ifndef _WIN32
    int fd = ::socket(AF_INET, SOCK_DGRAM, 0);
    if (fd < 0) { set_os_error_from_errno(); return -1; }
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(static_cast<uint16_t>(port));
    addr.sin_addr.s_addr = (host && *host) ? ::inet_addr(host) : htonl(INADDR_ANY);
    if (::bind(fd, reinterpret_cast<sockaddr*>(&addr), sizeof(addr)) != 0) {
        set_os_error_from_errno(); ::close(fd); return -1;
    }
    return static_cast<int64_t>(fd);
#else
    (void)host; (void)port; return -1;
#endif
}

int64_t first_net_udp_send(int64_t fd, const char* host, int64_t port, const char* data) {
#ifndef _WIN32
    if (fd < 0 || !host || !data) return -1;
    sockaddr_in addr{};
    addr.sin_family = AF_INET;
    addr.sin_port = htons(static_cast<uint16_t>(port));
    addr.sin_addr.s_addr = ::inet_addr(host);
    ssize_t n = ::sendto(static_cast<int>(fd), data, std::strlen(data), 0,
                         reinterpret_cast<sockaddr*>(&addr), sizeof(addr));
    if (n < 0) { set_os_error_from_errno(); return -1; }
    return static_cast<int64_t>(n);
#else
    (void)fd; (void)host; (void)port; (void)data; return -1;
#endif
}

const char* first_net_udp_recv(int64_t fd) {
#ifndef _WIN32
    if (fd < 0) return strdup_heap("");
    char buf[65536];
    sockaddr_storage src{};
    socklen_t srclen = sizeof(src);
    ssize_t n = ::recvfrom(static_cast<int>(fd), buf, sizeof(buf) - 1, 0,
                           reinterpret_cast<sockaddr*>(&src), &srclen);
    if (n < 0) { set_os_error_from_errno(); return strdup_heap(""); }
    buf[n] = '\0';
    return strdup_heap(buf);
#else
    (void)fd; return strdup_heap("");
#endif
}

// ── Http additions ────────────────────────────────────────────────────────────

const char* first_http_resp_header(int64_t resp, const char* name) {
#ifndef _WIN32
    auto* r = static_cast<HttpResponse*>(handle_to_ptr(resp));
    if (!r || !name) return strdup_heap("");
    std::string key = "\"";
    key += name;
    key += "\":\"";
    const std::string& json = r->headers_json;
    auto pos = json.find(key);
    if (pos == std::string::npos) return strdup_heap("");
    pos += key.size();
    auto end = json.find('"', pos);
    if (end == std::string::npos) return strdup_heap("");
    return strdup_heap(json.substr(pos, end - pos).c_str());
#else
    (void)resp; (void)name; return strdup_heap("");
#endif
}

} // extern "C"
