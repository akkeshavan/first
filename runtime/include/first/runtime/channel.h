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
// Block until one of channels[0..n-1] has data; store value in *out.
// Returns index of the ready channel (0..n-1).
// If nonblocking != 0, returns -1 immediately when no channel has data.
int   first_channel_select(void** channels, int n, void** out, int nonblocking);

#ifdef __cplusplus
}
#endif
