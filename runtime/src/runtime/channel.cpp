#include "first/runtime/channel.h"
#include <mutex>
#include <condition_variable>
#include <deque>
#include <cstddef>

namespace {

struct Channel {
    std::mutex m;
    std::condition_variable cv;
    std::deque<void*> queue;
};

} // namespace

extern "C" {

void* first_channel_new(void) {
    return static_cast<void*>(new Channel());
}

void first_channel_send(void* channel, void* value) {
    if (!channel) return;
    Channel* c = static_cast<Channel*>(channel);
    {
        std::lock_guard<std::mutex> lock(c->m);
        c->queue.push_back(value);
    }
    c->cv.notify_one();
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

} // extern "C"
