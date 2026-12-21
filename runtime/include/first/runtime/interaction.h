#pragma once
#include <cstdint>
#include <cstddef>
#include <vector>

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

} } // namespace first::runtime

extern "C" {
    first::runtime::InteractionNode* first_interaction_pure(void* value);
    first::runtime::InteractionNode* first_interaction_bind(
        first::runtime::InteractionNode* m, void* funcptr, void* envptr);
    first::runtime::InteractionNode* first_interaction_effect(
        int32_t tag, void* arg0, void* arg1);

    // Trampoline executor — loop-based, never recursive
    void* first_run_interaction(first::runtime::InteractionNode* m);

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
