#pragma once
#include <cstdint>
#include <cstddef>
#include <vector>
#include <string>

namespace first { namespace runtime {

// Tags for which built-in effect to execute in the trampoline
enum class EffectTag : int32_t {
    Println  = 0,
    Print    = 1,
    ReadLine = 2,
    ReadFile = 3,
    WriteFile = 4,
    Eprintln = 5,
    Sleep    = 6,
};

// A node in the deferred computation tree.
// Interaction<T> at runtime is a pointer to one of these nodes.
struct InteractionNode {
    enum class Kind : int32_t { Return, Effect, Bind } kind;

    struct ReturnData { void* value; };
    struct EffectData { EffectTag tag; void* arg0; void* arg1; };
    // funcptr/envptr mirror First's closure layout {funcptr, envptr}.
    // If envptr is null, call funcptr(val); else call funcptr(envptr, val).
    struct BindData   { InteractionNode* inner; void* funcptr; void* envptr; };

    union { ReturnData ret; EffectData eff; BindData bind; };
};

// ── Phase 2: User-defined effect handler stack ────────────────────────────────
//
// A HandlerEntry pairs an op name with the closure that implements it.
// A HandlerFrame is pushed by withHandler and popped on exit.
// first_effect_dispatch searches the top frame by op name.

struct HandlerEntry {
    const char* opName;   // null-terminated op name (points to IR constant data)
    void* closurePtr;     // pointer to { funcptr: ptr, envptr: ptr } closure struct
};

struct HandlerFrame {
    HandlerEntry* entries;
    int32_t count;
};

} } // namespace first::runtime

extern "C" {
    first::runtime::InteractionNode* first_interaction_pure(void* value);
    first::runtime::InteractionNode* first_interaction_bind(
        first::runtime::InteractionNode* m, void* funcptr, void* envptr);
    first::runtime::InteractionNode* first_interaction_effect(
        int32_t tag, void* arg0, void* arg1);

    // Trampoline executor — loop-based, never recursive
    void* first_run_interaction(first::runtime::InteractionNode* m);

    // ── Phase 2: effect handler stack ────────────────────────────────────────
    // Push a handler frame containing op_count entries onto the thread-local stack.
    // entries: array of { opName, closurePtr } pairs (closurePtr → { funcptr, envptr }).
    void first_push_handler(first::runtime::HandlerEntry* entries, int32_t op_count);
    // Pop the most recently pushed handler frame.
    void first_pop_handler(void);
    // Dispatch to the current handler's closure for op_name.
    // num_args: 0, 1, or 2.  Returns the closure's return value.
    void* first_effect_dispatch(const char* op_name, int32_t num_args, void* arg0, void* arg1);
    // All-in-one: push handler, call body closure, pop, return result.
    // entries/op_count describe the handler's ops; body_{funcptr,envptr} is the body closure.
    void* first_with_handler(first::runtime::HandlerEntry* entries, int32_t op_count,
                              void* body_funcptr, void* body_envptr);

    // Deferred I/O constructors — create nodes, do NOT execute
    first::runtime::InteractionNode* first_interaction_println(void* str);
    first::runtime::InteractionNode* first_interaction_print(void* str);
    first::runtime::InteractionNode* first_interaction_readline();
    first::runtime::InteractionNode* first_interaction_readfile(void* path);
    first::runtime::InteractionNode* first_interaction_writefile(void* path, void* content);
    first::runtime::InteractionNode* first_interaction_eprintln(void* str);
    first::runtime::InteractionNode* first_interaction_sleep(int64_t ms_as_int);
    first::runtime::InteractionNode* noOpInteraction();
}
