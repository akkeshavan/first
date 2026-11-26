#pragma once

#ifdef __cplusplus
extern "C" {
#endif

// Channel runtime: unbounded FIFO queues for concurrent communication.
// Values are passed as opaque pointers (void*); the caller is responsible for boxing/unboxing.

void* first_channel_new(void);
void  first_channel_send(void* channel, void* value);
void* first_channel_recv(void* channel);
// Returns NULL immediately if channel is empty (non-blocking try).
void* first_channel_try_recv(void* channel);

#ifdef __cplusplus
}
#endif
