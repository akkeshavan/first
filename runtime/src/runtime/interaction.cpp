#include "first/runtime/interaction.h"
#include "first/runtime/io.h"
#include "first/runtime/stdlib.h"
#include <cstring>
#include <cstdlib>
#include <chrono>
#include <thread>
#include <iostream>

using Node = first::runtime::InteractionNode;
using ET   = first::runtime::EffectTag;

// ── Constructors ──────────────────────────────────────────────────────────────

extern "C" Node* first_interaction_pure(void* value) {
    auto* n = new Node{};
    n->kind = Node::Kind::Return;
    n->ret.value = value;
    return n;
}

extern "C" Node* first_interaction_bind(Node* m, void* funcptr, void* envptr) {
    auto* n = new Node{};
    n->kind = Node::Kind::Bind;
    n->bind.inner   = m;
    n->bind.funcptr = funcptr;
    n->bind.envptr  = envptr;
    return n;
}

extern "C" Node* first_interaction_effect(int32_t tag, void* arg0, void* arg1) {
    auto* n = new Node{};
    n->kind = Node::Kind::Effect;
    n->eff.tag  = static_cast<ET>(tag);
    n->eff.arg0 = arg0;
    n->eff.arg1 = arg1;
    return n;
}

// ── Continuation caller ───────────────────────────────────────────────────────
// Mirrors First's invokeClosure convention: {funcptr, envptr}.
// If envptr is null, the closure captured nothing: call funcptr(val).
// Otherwise: call funcptr(envptr, val).
static Node* callCont(void* funcptr, void* envptr, void* val) {
    if (envptr) {
        auto fn = reinterpret_cast<Node* (*)(void*, void*)>(funcptr);
        return fn(envptr, val);
    } else {
        auto fn = reinterpret_cast<Node* (*)(void*)>(funcptr);
        return fn(val);
    }
}

// ── THE TRAMPOLINE ────────────────────────────────────────────────────────────
// Loop-based executor — never calls itself recursively.
// Uses an explicit std::vector as the continuation stack so long chains
// (e.g. countDown(1_000_000)) never overflow the C call stack.
extern "C" void* first_run_interaction(Node* m) {
    struct Frame { void* funcptr; void* envptr; };
    std::vector<Frame> stack;
    Node* current = m;

    while (true) {
        switch (current->kind) {

            case Node::Kind::Return: {
                void* val = current->ret.value;
                if (stack.empty()) return val;
                Frame f = stack.back(); stack.pop_back();
                current = callCont(f.funcptr, f.envptr, val);
                break;
            }

            case Node::Kind::Effect: {
                void* result = nullptr;
                // First's String ABI: strings are raw char* (null-terminated C strings)
                auto str0 = static_cast<const char*>(current->eff.arg0);
                auto str1 = static_cast<const char*>(current->eff.arg1);
                switch (current->eff.tag) {
                    case ET::Println:
                        first::runtime::println(str0);
                        result = nullptr; // Unit → null pointer
                        break;
                    case ET::Print:
                        first::runtime::print(str0);
                        result = nullptr;
                        break;
                    case ET::ReadLine: {
                        // readLine() returns a pointer to a static buffer; dup for safety
                        const char* line = ::readLine();
                        if (line) {
                            char* copy = new char[strlen(line) + 1];
                            strcpy(copy, line);
                            result = copy;
                        } else {
                            result = nullptr;
                        }
                        break;
                    }
                    case ET::ReadFile: {
                        // readFile returns char* (heap or null); return as-is
                        result = const_cast<char*>(::readFile(str0));
                        break;
                    }
                    case ET::WriteFile: {
                        ::writeFile(str0, str1);
                        result = nullptr; // Unit result
                        break;
                    }
                    case ET::Eprintln:
                        std::cerr << (str0 ? str0 : "") << std::endl;
                        result = nullptr;
                        break;
                    case ET::Sleep: {
                        int64_t ms = reinterpret_cast<int64_t>(current->eff.arg0);
                        if (ms > 0)
                            std::this_thread::sleep_for(std::chrono::milliseconds(ms));
                        result = nullptr;
                        break;
                    }
                }
                if (stack.empty()) return result;
                Frame f = stack.back(); stack.pop_back();
                current = callCont(f.funcptr, f.envptr, result);
                break;
            }

            case Node::Kind::Bind: {
                // Don't call the continuation yet.
                // Save it and process inner next iteration.
                stack.push_back({current->bind.funcptr, current->bind.envptr});
                current = current->bind.inner;
                break;
            }
        }
    }
}

// ── Deferred I/O constructors ─────────────────────────────────────────────────

extern "C" Node* first_interaction_println(void* str) {
    return first_interaction_effect((int32_t)ET::Println, str, nullptr);
}
extern "C" Node* first_interaction_print(void* str) {
    return first_interaction_effect((int32_t)ET::Print, str, nullptr);
}
extern "C" Node* first_interaction_readline() {
    return first_interaction_effect((int32_t)ET::ReadLine, nullptr, nullptr);
}
extern "C" Node* first_interaction_readfile(void* path) {
    return first_interaction_effect((int32_t)ET::ReadFile, path, nullptr);
}
extern "C" Node* first_interaction_writefile(void* path, void* content) {
    return first_interaction_effect((int32_t)ET::WriteFile, path, content);
}
extern "C" Node* first_interaction_eprintln(void* str) {
    return first_interaction_effect((int32_t)ET::Eprintln, str, nullptr);
}
extern "C" Node* noOpInteraction() {
    return first_interaction_pure(nullptr);
}
extern "C" Node* first_interaction_sleep(int64_t ms_as_int) {
    // Sleep takes ms as int64_t but stored as void*; reinterpret for storage
    return first_interaction_effect((int32_t)ET::Sleep,
        reinterpret_cast<void*>(ms_as_int), nullptr);
}
