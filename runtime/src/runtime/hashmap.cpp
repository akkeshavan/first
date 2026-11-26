#include "first/runtime/gc_alloc.h"
#include <cstring>
#include <cstdint>
#include <cstdlib>
#include <string>
#include <unordered_map>
#include <vector>

// ── helpers ───────────────────────────────────────────────────────────────────

static char* hm_strdup(const char* s) {
    if (!s) return nullptr;
    size_t n = std::strlen(s) + 1;
    char* p = static_cast<char*>(first_alloc(n));
    if (p) std::memcpy(p, s, n);
    return p;
}

// Must match FIRST_ARRAY_MAGIC in stdlib.cpp so first_array_length() can read the header.
static const int64_t kArrayMagic = 0x4652535441525259LL;

static char* hm_array_alloc(int64_t len, size_t elem_size) {
    size_t total = (size_t)16 + (size_t)len * elem_size;
    char* block = static_cast<char*>(first_alloc(total));
    if (!block) return nullptr;
    *reinterpret_cast<int64_t*>(block)      = kArrayMagic;
    *reinterpret_cast<int64_t*>(block + 8)  = len;
    return block + 16;
}

// ── HashMap (string key → int64_t value) ─────────────────────────────────────

typedef std::unordered_map<std::string, int64_t> FirstHashMap;

extern "C" {

int64_t first_hashmap_new() {
    return (int64_t)(uintptr_t)(new FirstHashMap());
}

void first_hashmap_insert(int64_t map, const char* key, int64_t value) {
    if (!map || !key) return;
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    (*m)[std::string(key)] = value;
}

int64_t first_hashmap_get(int64_t map, const char* key) {
    if (!map || !key) return 0;
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    auto it = m->find(std::string(key));
    return (it != m->end()) ? it->second : 0;
}

int64_t first_hashmap_contains(int64_t map, const char* key) {
    if (!map || !key) return 0;
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    return m->count(std::string(key)) > 0 ? 1 : 0;
}

void first_hashmap_remove(int64_t map, const char* key) {
    if (!map || !key) return;
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    m->erase(std::string(key));
}

int64_t first_hashmap_size(int64_t map) {
    if (!map) return 0;
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    return (int64_t)m->size();
}

void* first_hashmap_keys(int64_t map) {
    if (!map) return hm_array_alloc(0, sizeof(char*));
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    int64_t n = (int64_t)m->size();
    char* out = hm_array_alloc(n, sizeof(char*));
    if (!out) return hm_array_alloc(0, sizeof(char*));
    char** arr = reinterpret_cast<char**>(out);
    int64_t i = 0;
    for (const auto& kv : *m) arr[i++] = hm_strdup(kv.first.c_str());
    return out;
}

void* first_hashmap_values(int64_t map) {
    if (!map) return hm_array_alloc(0, sizeof(int64_t));
    FirstHashMap* m = (FirstHashMap*)(uintptr_t)map;
    int64_t n = (int64_t)m->size();
    char* out = hm_array_alloc(n, sizeof(int64_t));
    if (!out) return hm_array_alloc(0, sizeof(int64_t));
    int64_t* arr = reinterpret_cast<int64_t*>(out);
    int64_t i = 0;
    for (const auto& kv : *m) arr[i++] = kv.second;
    return out;
}

void first_hashmap_free(int64_t map) {
    if (!map) return;
    delete (FirstHashMap*)(uintptr_t)map;
}

} // extern "C"

// ── HashMap (int64_t key → int64_t value) ────────────────────────────────────

typedef std::unordered_map<int64_t, int64_t> FirstIntHashMap;

extern "C" {

int64_t first_hashmap_int_new() {
    return (int64_t)(uintptr_t)(new FirstIntHashMap());
}

void first_hashmap_int_insert(int64_t map, int64_t key, int64_t value) {
    if (!map) return;
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    (*m)[key] = value;
}

int64_t first_hashmap_int_get(int64_t map, int64_t key) {
    if (!map) return 0;
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    auto it = m->find(key);
    return (it != m->end()) ? it->second : 0;
}

int64_t first_hashmap_int_contains(int64_t map, int64_t key) {
    if (!map) return 0;
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    return m->count(key) > 0 ? 1 : 0;
}

void first_hashmap_int_remove(int64_t map, int64_t key) {
    if (!map) return;
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    m->erase(key);
}

int64_t first_hashmap_int_size(int64_t map) {
    if (!map) return 0;
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    return (int64_t)m->size();
}

void* first_hashmap_int_keys(int64_t map) {
    if (!map) return hm_array_alloc(0, sizeof(int64_t));
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    int64_t n = (int64_t)m->size();
    char* out = hm_array_alloc(n, sizeof(int64_t));
    if (!out) return hm_array_alloc(0, sizeof(int64_t));
    int64_t* arr = reinterpret_cast<int64_t*>(out);
    int64_t i = 0;
    for (const auto& kv : *m) arr[i++] = kv.first;
    return out;
}

void* first_hashmap_int_values(int64_t map) {
    if (!map) return hm_array_alloc(0, sizeof(int64_t));
    FirstIntHashMap* m = (FirstIntHashMap*)(uintptr_t)map;
    int64_t n = (int64_t)m->size();
    char* out = hm_array_alloc(n, sizeof(int64_t));
    if (!out) return hm_array_alloc(0, sizeof(int64_t));
    int64_t* arr = reinterpret_cast<int64_t*>(out);
    int64_t i = 0;
    for (const auto& kv : *m) arr[i++] = kv.second;
    return out;
}

void first_hashmap_int_free(int64_t map) {
    if (!map) return;
    delete (FirstIntHashMap*)(uintptr_t)map;
}

} // extern "C" (int hashmap)
