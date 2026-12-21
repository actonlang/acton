/*
 * Copyright (C) 2019-2021 Data Ductus AB
 *
 * Redistribution and use in source and binary forms, with or without modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice, this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice, this list of conditions and the following disclaimer in the documentation and/or other materials provided with the distribution.
 *
 * 3. Neither the name of the copyright holder nor the names of its contributors may be used to endorse or promote products derived from this software without specific prior written permission.
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
 */

#ifdef __linux__
#ifndef _GNU_SOURCE
#define _GNU_SOURCE 1
#endif
#endif

#define GC_THREADS 1
#include <gc.h>

#if defined(_WIN32) || defined(_WIN64)
#else
#include <sys/ioctl.h>
#include <termios.h>
#endif
#include <stdlib.h>
#include <unistd.h>
#include <uv.h>

#include "env.h"

#include "../rts/io.h"
#include "../rts/log.h"

extern char rts_exit;
extern int return_val;
#if defined(_WIN32) || defined(_WIN64)
#else
extern bool stdin_attr_changed;
#endif


// Stdio ///////////////////////////////////////////////////////////////////////

// A value is written with one fwrite, so that a node is not interleaved with
// output from other threads; a node is copied into one buffer first.
static void stdio_write_str(FILE *f, B_str s) {
    unsigned char *copy = NULL;
    const unsigned char *p = actStrRead(s, &copy);
    fwrite(p, 1, s->nbytes, f);
    free(copy);
}

static void stdio_write_bytes(FILE *f, B_bytes b) {
    unsigned char *copy = NULL;
    const unsigned char *p = actBytesRead(b, &copy);
    fwrite(p, 1, b->nbytes, f);
    free(copy);
}

$R B_StdioD_outG_local (B_Stdio self, $Cont c$cont, B_str s) {
    stdio_write_str(stdout, s);
    return $R_CONT(c$cont, B_None);
}

$R B_StdioD_errG_local (B_Stdio self, $Cont c$cont, B_str s) {
    stdio_write_str(stderr, s);
    return $R_CONT(c$cont, B_None);
}

$R B_StdioD_outbG_local (B_Stdio self, $Cont c$cont, B_bytes b) {
    stdio_write_bytes(stdout, b);
    return $R_CONT(c$cont, B_None);
}

$R B_StdioD_errbG_local (B_Stdio self, $Cont c$cont, B_bytes b) {
    stdio_write_bytes(stderr, b);
    return $R_CONT(c$cont, B_None);
}

#if defined(_WIN32) || defined(_WIN64)
#else
// While stdin is in raw mode, stdin_raw is set and stdin_cooked_attr holds the
// settings from before raw mode, which set_stdin(raw=False) puts back. Only
// the Stdio actor reads and writes them.
static bool stdin_raw = false;
static struct termios stdin_cooked_attr;

// Raw mode, like UV_TTY_MODE_RAW of libuv: every byte is passed on as it
// arrives, without echo, signals (ISIG: ^C ^Z ^\), flow control (IXON: ^S ^Q),
// literal next and delayed suspend (IEXTEN: ^V, and ^Y on macOS) or CR to NL
// mapping. The output flags are not changed, so OPOST and ONLCR keep turning
// "\n" into CR LF.
static void make_raw(struct termios *attr) {
    attr->c_iflag &= ~(BRKINT | ICRNL | IGNCR | INLCR | INPCK | ISTRIP | IXON);
    attr->c_cflag = (attr->c_cflag & ~CSIZE) | CS8;
    attr->c_lflag &= ~(ECHO | ICANON | IEXTEN | ISIG);
    attr->c_cc[VMIN] = 1;
    attr->c_cc[VTIME] = 0;
}
#endif

$R B_StdioD_set_stdinG_local (B_Stdio self, $Cont c$cont, B_bool canonical, B_bool echo, B_bool raw) {
#if defined(_WIN32) || defined(_WIN64)
#else
    struct termios attr;
    if (tcgetattr(STDIN_FILENO, &attr) != 0)
        return $R_CONT(c$cont, B_None);

    if (raw != NULL) {
        if (fromB_bool(raw) == true) {
            if (!stdin_raw)
                stdin_cooked_attr = attr;
            stdin_raw = true;
            make_raw(&attr);
        } else if (stdin_raw) {
            stdin_raw = false;
            attr = stdin_cooked_attr;
        }
    }

    if (canonical != NULL) {
        if (fromB_bool(canonical) == true) {
            attr.c_lflag |= ICANON; // Set ICANON flag
        } else {
            attr.c_lflag &= ~ICANON; // Remove ICANON flag
        }
    }

    if (echo != NULL) {
        if (fromB_bool(echo) == true) {
            attr.c_lflag |= ECHO;
        } else {
            attr.c_lflag &= ~ECHO;
        }
    }

    stdin_attr_changed = true;
    tcsetattr(STDIN_FILENO, TCSANOW, &attr);
#endif
    return $R_CONT(c$cont, B_None);
}

// A terminal that reports no size gives 0 columns and 0 rows, like a new
// pseudo terminal. On Windows the size is that of the visible window of the
// console, not of its scrollback buffer.
$R B_StdioD_term_sizeG_local (B_Stdio self, $Cont c$cont) {
    int64_t columns = 0;
    int64_t rows = 0;
#if defined(_WIN32) || defined(_WIN64)
    CONSOLE_SCREEN_BUFFER_INFO info;
    if (GetConsoleScreenBufferInfo(GetStdHandle(STD_OUTPUT_HANDLE), &info)) {
        columns = (int64_t)info.srWindow.Right - info.srWindow.Left + 1;
        rows = (int64_t)info.srWindow.Bottom - info.srWindow.Top + 1;
    }
#else
    struct winsize size;
    if (ioctl(STDOUT_FILENO, TIOCGWINSZ, &size) == 0) {
        columns = size.ws_col;
        rows = size.ws_row;
    }
#endif
    if (columns <= 0 || rows <= 0)
        return $R_CONT(c$cont, B_None);
    return $R_CONT(c$cont, $NEWTUPLE(2, to$int(columns), to$int(rows)));
}

// The one stdin reader of the process: a libuv handle, or for a file a chain
// of read requests, chosen by what file descriptor 0 refers to. It passes each
// read to stdin_cb, the callback of the last stdin_install, and then None once
// stdin has ended, at the end of the input or because reading failed.
// Installing a callback again replaces stdin_cb, and reading goes on where it
// was. A second reader on a terminal would race the first for its bytes,
// since libuv opens the terminal anew for each handle. When stdin ends the
// reader stops, so a later stdin_install starts a new one. libuv does not
// close file descriptors 0, 1 and 2 when it closes a handle, so the new reader
// reads stdin from where the old one ended. A file or a pipe that has ended
// ends again at once, and a terminal gives the input after Ctrl-D.
//
// The reader runs on the loop of the worker that the Stdio actor is pinned
// to, so only that worker's thread reads and writes these. Static storage is a
// root for the collector, which keeps the callback alive.
static $action stdin_cb = NULL;
static bool stdin_reading = false;

// The handle of a terminal, pipe or TCP socket. libuv links it into the loop
// and writes pointers into it, so it is rescanned memory. io_close keeps a
// closed handle alive until libuv has closed it.
typedef union {
    uv_handle_t handle;
    uv_stream_t stream;
    uv_tty_t tty;
    uv_pipe_t pipe;
    uv_tcp_t tcp;
} stdin_handle_t;

// A regular file or a character device such as /dev/null is always readable,
// so libuv cannot poll it. uv_fs_read runs each read() on the libuv thread
// pool and then calls read_stdin_file on the loop. libuv joins the thread pool
// at exit, so this is only for files where read() does not wait for input.
// The request is static: while read() runs, only the stack of a pool thread
// refers to it, and the collector does not scan those stacks.
#define STDIN_FILE_BUF_SIZE 65536
static uv_fs_t stdin_file_req;
// libc memory, since the kernel writes into it (see alloc_buffer)
static char *stdin_file_buf = NULL;

static void deliver_stdin(const char *data, ssize_t nread) {
    stdin_cb->$class->__asyn__(stdin_cb, actBytesFromCStringLengthCopy(data, nread));
}

static void end_stdin(void) {
    stdin_reading = false;
    stdin_cb->$class->__asyn__(stdin_cb, B_None);
}

void read_stdin(uv_stream_t *stream, ssize_t nread, const uv_buf_t *buf) {
    if (nread > 0) {
        deliver_stdin(buf->base, nread);
    } else if (nread < 0) {
        if (nread != UV_EOF)
            log_error("Error reading stdin: %s", uv_strerror(nread));
        io_close((uv_handle_t *)stream);
        end_stdin();
    }
}

static void read_stdin_file(uv_fs_t *req);

static int read_stdin_file_next(uv_loop_t *loop) {
    uv_buf_t buf = uv_buf_init(stdin_file_buf, STDIN_FILE_BUF_SIZE);
    return uv_fs_read(loop, &stdin_file_req, STDIN_FILENO, &buf, 1, -1, read_stdin_file);
}

static void read_stdin_file(uv_fs_t *req) {
    ssize_t nread = req->result;
    uv_fs_req_cleanup(req);
    if (nread > 0) {
        deliver_stdin(stdin_file_buf, nread);
        int r = read_stdin_file_next(req->loop);
        if (r == 0)
            return;
        log_error("Error reading stdin: %s", uv_strerror(r));
    } else if (nread < 0) {
        log_error("Error reading stdin: %s", uv_strerror(nread));
    }
    free(stdin_file_buf);
    stdin_file_buf = NULL;
    end_stdin();
}

static int start_stdin_file(uv_loop_t *loop) {
    stdin_file_buf = malloc(STDIN_FILE_BUF_SIZE);
    if (stdin_file_buf == NULL)
        return UV_ENOMEM;
    int r = read_stdin_file_next(loop);
    if (r < 0) {
        free(stdin_file_buf);
        stdin_file_buf = NULL;
        return r;
    }
    stdin_reading = true;
    return 0;
}

static int start_stdin(uv_loop_t *loop) {
    uv_handle_type type = uv_guess_handle(STDIN_FILENO);
    if (type == UV_FILE)
        return start_stdin_file(loop);
    stdin_handle_t *h = acton_malloc_rescanned(sizeof(stdin_handle_t));
    int r;
    switch (type) {
    case UV_TTY:
        r = uv_tty_init(loop, &h->tty, STDIN_FILENO, 1);
        if (r < 0)
            return r;
        break;
    case UV_NAMED_PIPE:
        r = uv_pipe_init(loop, &h->pipe, 0);
        if (r < 0)
            return r;
        r = uv_pipe_open(&h->pipe, STDIN_FILENO);
        break;
    case UV_TCP:
        r = uv_tcp_init(loop, &h->tcp);
        if (r < 0)
            return r;
        r = uv_tcp_open(&h->tcp, STDIN_FILENO);
        break;
    default:
        log_error("Unable to read stdin: it is not a terminal, pipe, TCP socket or file");
        end_stdin();
        return 0;
    }
    if (r == 0)
        r = uv_read_start(&h->stream, alloc_buffer, read_stdin);
    if (r < 0) {
        io_close(&h->handle);
        return r;
    }
    stdin_reading = true;
    return 0;
}

$R B_StdioD__install_stdin_bytesG_local (B_Stdio self, $Cont c$cont, $action cb) {
    stdin_cb = cb;
    if (stdin_reading)
        return $R_CONT(c$cont, B_None);
    // This should be the only call in Stdio that uses the libuv loop, so it is
    // safe to pin affinity here (and not earlier).
    pin_actor_affinity();
    int r = start_stdin(get_uv_loop());
    if (r < 0) {
        log_error("Unable to read stdin: %s", uv_strerror(r));
        end_stdin();
    }
    return $R_CONT(c$cont, B_None);
}


// Env /////////////////////////////////////////////////////////////////////////

$R B_EnvD_exitG_local (B_Env self, $Cont c$cont, int64_t n) {
    return_val = n;
    rts_shutdown();
    return $R_CONT(c$cont, B_None);
}


B_WorldCap B_WorldCapG_new() {
    B_WorldCap $tmp = acton_new(sizeof(struct B_WorldCap), &B_WorldCapG_methods, B_WorldCapG_GCKIND);
    //   B_WorldCapG_methods.__init__($tmp);
    return $tmp;
}

B_NoneType B_WorldCapD___init__ (B_WorldCap self) {
    return B_None;
}

