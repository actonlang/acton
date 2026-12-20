#ifdef ACTON_THREADS
#define GC_THREADS 1
#endif
#include <gc.h>

#include "io.h"

#include <uv.h>
#include <stdlib.h>
#include <unistd.h>

#include "log.h"
#include "log.h"

extern char rts_exit;

uv_loop_t *get_uv_loop() {
    WorkerCtx wctx = GET_WCTX();
    return (uv_loop_t *)wctx->uv_loop;
}

// Read buffer for the libuv read callbacks, one per thread, from libc malloc.
// libuv calls the alloc callback and then the read callback for the same
// buffer, on the thread that runs the loop, and every read callback copies
// the data out before it returns, so the next read can reuse the buffer.
static _Thread_local char *io_read_buf = NULL;
static _Thread_local size_t io_read_buf_size = 0;

void alloc_buffer(uv_handle_t *handle, size_t size, uv_buf_t *buf) {
    if (io_read_buf_size < size) {
        char *p = realloc(io_read_buf, size);
        if (p == NULL) {
            // libuv passes UV_ENOBUFS to the read callback
            *buf = uv_buf_init(NULL, 0);
            return;
        }
        io_read_buf = p;
        io_read_buf_size = size;
    }
    *buf = uv_buf_init(io_read_buf, size);
}

static void io_close_cb(uv_handle_t *handle) {
    GC_free(handle->data);
    handle->data = NULL;
}

static void io_close_pin(uv_handle_t *handle) {
    void **cell = GC_malloc_uncollectable(sizeof(void *));
    *cell = handle;
    handle->data = cell;
}

void io_close(uv_handle_t *handle) {
    io_close_pin(handle);
    uv_close(handle, io_close_cb);
}

void io_close_reset(uv_tcp_t *handle) {
    io_close_pin((uv_handle_t *)handle);
    // Fails while a shutdown is in progress, and then closes nothing
    if (uv_tcp_close_reset(handle, io_close_cb) != 0)
        uv_close((uv_handle_t *)handle, io_close_cb);
}

void *io_request_alloc(size_t size, void *owner, void *handle, void *value) {
    uv_req_t *req = calloc(1, size);
    if (req == NULL)
        return NULL;
    struct io_request_data *data = GC_malloc_uncollectable(sizeof(*data));
    if (data == NULL) {
        free(req);
        return NULL;
    }
    data->owner = owner;
    data->handle = handle;
    data->value = value;
    req->data = data;
    return req;
}

void io_request_free(void *request) {
    uv_req_t *req = request;
    if (req != NULL) {
        GC_free(req->data);
        free(req);
    }
}

// A write request with its buffer array, which lives as long as the request:
// the documentation of WSASend says both that the array must stay valid until
// the send completes and that the call copies it.
struct io_write_req {
    uv_write_t req;
    uv_buf_t buf;
};

int io_stream_write(uv_stream_t *stream, char *data, size_t len, void *owner, uv_write_cb cb) {
    uv_buf_t bufs[io_nbufs(len)];
    unsigned int nbufs = io_bufs(bufs, data, len);
    for (unsigned int i = 0; i < nbufs; i++) {
        struct io_write_req *w = io_request_alloc(sizeof(*w), owner, stream, data);
        if (w == NULL)
            return UV_ENOMEM;
        w->buf = bufs[i];
        int r = uv_write(&w->req, stream, &w->buf, 1, cb);
        if (r < 0) {
            io_request_free(w);
            return r;
        }
    }
    return 0;
}
