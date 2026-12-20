#pragma once

#ifdef __linux__
#ifndef _GNU_SOURCE
#define _GNU_SOURCE 1
#endif
#endif

#define GC_THREADS 1
#include <gc.h>

#include <uv.h>

#ifdef __gnu_linux__
    #define IS_GNU_LINUX
#elif  __APPLE__ && __MACH__
    #define IS_MACOS
#endif

extern uv_loop_t *aux_uv_loop;
uv_loop_t *get_uv_loop();

void alloc_buffer(uv_handle_t *handle, size_t size, uv_buf_t *buf);

// Close handle, which is in GC memory. libuv keeps a closing handle on its
// loop's closing list until the loop's next closing pass, linked from other
// handles, which may be in C library memory, where the collector does not see
// the links. A cell from GC_malloc_uncollectable in handle->data refers to the
// handle until the close callback frees the cell, so nothing may read
// handle->data after this. Like uv_close, call it once for a handle.
void io_close(uv_handle_t *handle);

// io_close with a reset (RST) rather than an orderly shutdown, unless a
// shutdown is in progress
void io_close_reset(uv_tcp_t *handle);

// uv_buf_init takes the length of a buffer as an unsigned int, and uv_buf_t
// holds it in a ULONG on Windows, so data is handed to libuv and tlsuv in
// pieces of at most this many bytes.
#define IO_MAX_BUF_LEN ((size_t)1 << 30)

// The number of pieces io_bufs splits len bytes into, at least one.
static inline unsigned int io_nbufs(size_t len) {
    return len == 0 ? 1 : (unsigned int)((len + IO_MAX_BUF_LEN - 1) / IO_MAX_BUF_LEN);
}

// Point bufs, which has room for io_nbufs(len) buffers, at the pieces of
// data[0..len] in order and return how many there are.
static inline unsigned int io_bufs(uv_buf_t *bufs, char *data, size_t len) {
    unsigned int n = io_nbufs(len);
    for (unsigned int i = 0; i < n; i++) {
        size_t off = (size_t)i * IO_MAX_BUF_LEN;
        size_t piece = len - off < IO_MAX_BUF_LEN ? len - off : IO_MAX_BUF_LEN;
        bufs[i] = uv_buf_init(data + off, (unsigned int)piece);
    }
    return n;
}

// The GC values of a pending libuv request. On Windows a request that the
// kernel has queued is held only by the I/O completion port, which the
// collector cannot scan, so the request itself is no root. The values stay
// as they are until io_request_free.
struct io_request_data {
    void *owner;
    void *handle;
    void *value;
};

// A cleared request of size bytes from the C library heap, whose data is an
// io_request_data in GC_malloc_uncollectable memory that holds owner, handle
// and value. NULL if there is no memory. io_request_free frees both, once
// libuv has called the request's callback or failed to queue it.
void *io_request_alloc(size_t size, void *owner, void *handle, void *value);
void io_request_free(void *request);

// Write data[0..len] to stream with one uv_write per piece, since macOS
// fails a writev of more than INT_MAX bytes in all. Every request is an
// io_request_alloc request that holds owner, stream and data until cb, which
// must call io_request_free. Returns 0, or the error of the first piece that
// could not be queued.
int io_stream_write(uv_stream_t *stream, char *data, size_t len, void *owner, uv_write_cb cb);
