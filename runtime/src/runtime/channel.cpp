#include "first/runtime/channel.h"
#include <mutex>
#include <condition_variable>
#include <atomic>
#include <deque>
#include <vector>
#include <algorithm>
#include <cstddef>

namespace {

struct Selector;

struct Channel {
    std::mutex m;
    std::condition_variable cv;
    std::deque<void*> queue;
    std::vector<Selector*> selectors; // select() waiters registered on this channel
};

// A Selector represents one in-flight first_channel_select() call.
// When any channel in the select gets a send, it sets done=true and notifies.
struct Selector {
    std::mutex m;
    std::condition_variable cv;
    std::atomic<bool> done{false};
};

} // namespace

extern "C" {

void* first_channel_new(void) {
    return static_cast<void*>(new Channel());
}

void first_channel_send(void* channel, void* value) {
    if (!channel) return;
    Channel* c = static_cast<Channel*>(channel);
    Selector* toNotify = nullptr;
    {
        std::lock_guard<std::mutex> lock(c->m);
        c->queue.push_back(value);
        // Wake one waiting select() caller, if any
        for (Selector* sel : c->selectors) {
            bool expected = false;
            if (sel->done.compare_exchange_strong(expected, true)) {
                toNotify = sel;
                break;
            }
        }
    }
    c->cv.notify_one();
    if (toNotify) {
        toNotify->cv.notify_one();
    }
}

void* first_channel_recv(void* channel) {
    if (!channel) return nullptr;
    Channel* c = static_cast<Channel*>(channel);
    std::unique_lock<std::mutex> lock(c->m);
    c->cv.wait(lock, [c] { return !c->queue.empty(); });
    void* val = c->queue.front();
    c->queue.pop_front();
    return val;
}

void* first_channel_try_recv(void* channel) {
    if (!channel) return nullptr;
    Channel* c = static_cast<Channel*>(channel);
    std::lock_guard<std::mutex> lock(c->m);
    if (c->queue.empty()) return nullptr;
    void* val = c->queue.front();
    c->queue.pop_front();
    return val;
}

int first_channel_select(void** channels, int n, void** out, int nonblocking) {
    if (n <= 0 || !channels || !out) return -1;

    // Fast path: try non-blocking round-robin first
    for (int i = 0; i < n; i++) {
        if (!channels[i]) continue;
        Channel* c = static_cast<Channel*>(channels[i]);
        std::lock_guard<std::mutex> lock(c->m);
        if (!c->queue.empty()) {
            *out = c->queue.front();
            c->queue.pop_front();
            return i;
        }
    }
    if (nonblocking) return -1;

    // Slow path: register as a waiter on all channels, then block.
    Selector sel;
    for (int i = 0; i < n; i++) {
        if (!channels[i]) continue;
        Channel* c = static_cast<Channel*>(channels[i]);
        std::lock_guard<std::mutex> lock(c->m);
        // Check again under lock before registering (avoid TOCTOU)
        if (!c->queue.empty()) {
            // A message arrived between our fast-path check and locking.
            // Deregister already-registered channels before returning.
            for (int j = 0; j < i; j++) {
                if (!channels[j]) continue;
                Channel* cj = static_cast<Channel*>(channels[j]);
                std::lock_guard<std::mutex> lj(cj->m);
                auto& sv = cj->selectors;
                sv.erase(std::remove(sv.begin(), sv.end(), &sel), sv.end());
            }
            *out = c->queue.front();
            c->queue.pop_front();
            return i;
        }
        c->selectors.push_back(&sel);
    }

    // Wait until a send() sets sel.done
    {
        std::unique_lock<std::mutex> slock(sel.m);
        sel.cv.wait(slock, [&sel] { return sel.done.load(); });
    }

    // Deregister from all channels
    for (int i = 0; i < n; i++) {
        if (!channels[i]) continue;
        Channel* c = static_cast<Channel*>(channels[i]);
        std::lock_guard<std::mutex> lock(c->m);
        auto& sv = c->selectors;
        sv.erase(std::remove(sv.begin(), sv.end(), &sel), sv.end());
    }

    // Try each channel; the message is in one of them
    for (int i = 0; i < n; i++) {
        if (!channels[i]) continue;
        Channel* c = static_cast<Channel*>(channels[i]);
        std::lock_guard<std::mutex> lock(c->m);
        if (!c->queue.empty()) {
            *out = c->queue.front();
            c->queue.pop_front();
            return i;
        }
    }

    // Rare: message was consumed by a concurrent recv() before we got here — retry.
    return first_channel_select(channels, n, out, 0);
}

} // extern "C"
