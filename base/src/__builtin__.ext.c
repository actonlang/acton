#include "rts/rts.c"
#include "builtin/env_rts.c"

static struct B_ValueError B_EnvVar_nul_name_error =
    STATIC_EXCEPTION(B_ValueError, "environment variable name contains a NUL byte");
static struct B_ValueError B_EnvVar_nul_value_error =
    STATIC_EXCEPTION(B_ValueError, "environment variable value contains a NUL byte");

void B___ext_init__() {
    str_describe();
}

B_str B_BaseExceptionD__name (B_BaseException self) {
    return actStrFromCStringCopy(unmangle_name(self->$class->$name));
}

B_str B_type(B_value a) {
    if (a)
        return actStrFromCStringCopy(unmangle_name(a->$class->$name));
    return B_None_str;
}

// Environment variable names and values are C strings, so they cannot hold
// a NUL byte. Reject one rather than cut the name or value short at it, and
// return a NUL-terminated copy to pass to libuv.
static const char *env_cstring(B_bytes b, B_ValueError nul_error) {
    char *res = acton_malloc_atomic(b->nbytes + 1);
    actBytesCopyTo((unsigned char *)res, b);
    if (memchr(res, 0, b->nbytes))
        RAISE_EXC(nul_error);
    res[b->nbytes] = '\0';
    return res;
}

$R B_EnvVarD_getenvbG_local (B_EnvVar self, $Cont C_cont, B_bytes name) {
    // uv_os_getenv is not threadsafe but our EnvVar actor forces serial execution

    // Try to use a small fixed size buffer
    size_t len = 256;
    char smallval[256];
    char *value = smallval;

    const char* env_var = env_cstring(name, &B_EnvVar_nul_name_error);

    // First, query the required buffer size by passing NULL as the buffer
    int r = uv_os_getenv(env_var, value, &len);
    if (r == UV_ENOENT) {
        // The environment variable does not exist
        return $R_CONT(C_cont, B_None);
    } else if (r == UV_ENOBUFS) {
        // Allocate the buffer and actually get the environment variable value
        value = (char*)acton_malloc(len);
        r = uv_os_getenv(env_var, value, &len);
    }
    if (r < 0) {
        RAISE(B_RuntimeError, $FORMAT("Failed to read the environment variable %s: %s", env_var, uv_strerror(r)));
    }
    return $R_CONT(C_cont, actBytesFromCStringCopy(value));
}

$R B_EnvVarD_setenvbG_local (B_EnvVar self, $Cont C_cont, B_bytes name, B_bytes value) {
    const char* env_var = env_cstring(name, &B_EnvVar_nul_name_error);
    const char* env_val = env_cstring(value, &B_EnvVar_nul_value_error);
    int r = uv_os_setenv(env_var, env_val);
    if (r < 0) {
        RAISE(B_RuntimeError, $FORMAT("Failed to set the environment variable %s: %s", env_var, uv_strerror(r)));
    }
    return $R_CONT(C_cont, B_None);
}

$R B_EnvVarD_unsetenvbG_local (B_EnvVar self, $Cont C_cont, B_bytes name) {
    const char* env_var = env_cstring(name, &B_EnvVar_nul_name_error);
    int r = uv_os_unsetenv(env_var);
    if (r < 0) {
        RAISE(B_RuntimeError, $FORMAT("Failed to unset the environment variable %s: %s", env_var, uv_strerror(r)));
    }
    return $R_CONT(C_cont, B_None);
}

// The per-thread CSPRNG behind env.random lives in base/__root.zig.
bool zig_env_random_fill(void *buf, size_t len);

// Declared in builtin/env.h, for modules that take an EnvRandom, such as
// std.crypto.aead.aes_gcm, to draw from the same generator.
void B_EnvRandom_fill(void *buf, size_t len) {
    if (!zig_env_random_fill(buf, len))
        RAISE(B_OSError, actStrFromCString("Unable to get secure random bytes from the operating system"));
}

uint64_t B_EnvRandomD_rand_u64 (B_EnvRandom self) {
    uint64_t res;
    B_EnvRandom_fill(&res, sizeof(res));
    return res;
}

B_bytes B_EnvRandomD_rand_bytes (B_EnvRandom self, int64_t len) {
    if (len < 0)
        RAISE(B_ValueError, $FORMAT("rand_bytes: n must not be negative, got %lld", (long long)len));
    B_bytes res = actBytesUnfilled(len);
    B_EnvRandom_fill(res->bytes, (size_t)len);
    return res;
}

// action def stdin_is_tty() -> bool:
$R B_StdioD_stdin_is_ttyG_local (B_Stdio self, $Cont C_cont) {
    return $R_CONT(C_cont, toB_bool(isatty(0)));
}

// action def stdout_is_tty() -> bool:
$R B_StdioD_stdout_is_ttyG_local (B_Stdio self, $Cont C_cont) {
    return $R_CONT(C_cont, toB_bool(isatty(1)));
}

// action def stderr_is_tty() -> bool:
$R B_StdioD_stderr_is_ttyG_local (B_Stdio self, $Cont C_cont) {
    return $R_CONT(C_cont, toB_bool(isatty(2)));
}

struct terminate_slot {
    // pid of child process started with terminate_on_exit=True, or 0 when unoccupied
    _Atomic int pid;
    struct terminate_slot *next;
};

// Only grows and never frees a slot, so signal handlers can read it without a lock
static _Atomic(struct terminate_slot *) terminate_slots = NULL;

// Put pid in the first slot with pid 0 (unoccupied) or create a new one
static struct terminate_slot *add_terminate_slot(int pid) {
    for (struct terminate_slot *s = atomic_load(&terminate_slots); s; s = s->next) {
        int expected = 0;
        if (atomic_compare_exchange_strong(&s->pid, &expected, pid))
            return s;
    }
    struct terminate_slot *s = malloc(sizeof(struct terminate_slot));
    if (s == NULL) {
        log_warn("Out of memory, process %d will not get SIGTERM at exit", pid);
        return NULL;
    }
    atomic_init(&s->pid, pid);
    s->next = atomic_load(&terminate_slots);
    // A failed exchange loads the new head into s->next
    while (!atomic_compare_exchange_weak(&terminate_slots, &s->next, s))
        ;
    return s;
}

// Send SIGTERM to the children that env.process started with
// terminate_on_exit and that still run. It uses only atomic loads and kill,
// so signal handlers can call it.
void terminate_child_processes(void) {
    for (struct terminate_slot *s = atomic_load(&terminate_slots); s; s = s->next) {
        int pid = atomic_load(&s->pid);
        if (pid > 0)
            uv_kill(pid, SIGTERM);
    }
}

struct child_process_data {
    B_Process process;
    $action on_stdout;
    $action on_stderr;
    struct terminate_slot *terminate_slot;
    uv_pipe_t stdin_pipe;
    uv_pipe_t stdout_pipe;
    uv_pipe_t stderr_pipe;
};

// Slot fd of the child gets file descriptor fd of this program, or a new pipe
// that this program reads or writes
static void child_stdio(uv_stdio_container_t *c, int fd, bool inherit, uv_pipe_t *pipe, int pipe_flags, struct child_process_data *process_data) {
    if (inherit) {
        c->flags = UV_INHERIT_FD;
        c->data.fd = fd;
    } else {
        uv_pipe_init(get_uv_loop(), pipe, 0);
        pipe->data = process_data;
        c->flags = UV_CREATE_PIPE | pipe_flags;
        c->data.stream = (uv_stream_t *)pipe;
    }
}

// Close the pipe of a stream that is not inherited, unless it is closing
// already: stdin might be closed from done_writing
static void close_child_pipe(uv_pipe_t *pipe, bool inherited) {
    if (!inherited && uv_is_closing((uv_handle_t *)pipe) == 0)
        io_close((uv_handle_t *)pipe);
}

static void child_process_exit_handler(uv_process_t *req, int64_t exit_status, int term_signal) {
    struct child_process_data *process_data = req->data;
    if (process_data->terminate_slot)
        atomic_store(&process_data->terminate_slot->pid, 0);
    close_child_pipe(&process_data->stdin_pipe, process_data->process->inherit_stdin);

    // Close the process handle
    io_close((uv_handle_t *)req);

    B_Process self = process_data->process;
    self->_p = NULL;

    // What the event loop sends goes out at once, while what actor code sends
    // waits until the actor's message ends. _create_process sends the None of
    // an inherited stdout or stderr as actor code, so on_exit goes out from
    // the Process actor, which handles _report_exit only after the message
    // that started the process.
    self->$class->_report_exit(self, exit_status, term_signal);
}

static void child_process_read_stderr(uv_stream_t *stream, ssize_t nread, const uv_buf_t *buf) {
    struct child_process_data *process_data = (struct child_process_data *)stream->data;
    B_Process self = process_data->process;
    $action2 f = ($action2)process_data->on_stderr;

    if (nread < 0) {
        if (nread == UV_EOF) {
            io_close((uv_handle_t *)stream);
            f->$class->__asyn__(f, self, B_None);
        } else {
            // Log and handle read error
            log_warn("Error reading from stderr");
        }
    } else if (nread > 0) {
        if (stream->data) {
            f->$class->__asyn__(f, self, actBytesFromCStringLengthCopy(buf->base, nread));
        }
    }
}

static void child_process_read_stdout(uv_stream_t *stream, ssize_t nread, const uv_buf_t *buf) {
    struct child_process_data *process_data = (struct child_process_data *)stream->data;
    B_Process self = process_data->process;
    $action2 f = ($action2)process_data->on_stdout;

    if (nread < 0) {
        if (nread == UV_EOF) {
            io_close((uv_handle_t *)stream);
            f->$class->__asyn__(f, self, B_None);
        } else {
            // Log and handle read error
            log_warn("Error reading from stdout");
        }
    } else if (nread > 0) {
        if (stream->data) {
            f->$class->__asyn__(f, self, actBytesFromCStringLengthCopy(buf->base, nread));
        }
    }
}

$R B_ProcessD_aidG_local(B_Process self, $Cont c$cont) {
    return $R_CONT(c$cont, toB_int(self->$globkey));
}

$R B_ProcessD__report_exitG_local(B_Process self, $Cont c$cont, int64_t exit_code, int64_t term_signal) {
    $action3 f = ($action3)self->on_exit;
    f->$class->__asyn__(f, self, toB_int(exit_code), toB_int(term_signal));
    return $R_CONT(c$cont, B_None);
}

// A process that cannot be started is reported through on_error like a failed
// spawn, with the command name up to any NUL byte in it
static $R process_start_error(B_Process self, $Cont c$cont, const char *reason) {
    B_str name = self->cmd->data[0];
    unsigned char *copy = NULL;
    const char *p = (const char *)actStrRead(name, &copy);
    int n = (int)strnlen(p, name->nbytes < 512 ? (size_t)name->nbytes : 512);
    char errmsg[1024];
    snprintf(errmsg, sizeof(errmsg), "Failed to spawn process '%.*s': %s", n, p, reason);
    free(copy);
    log_warn("%s", errmsg);
    $action2 f = ($action2)self->on_error;
    f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
    return $R_CONT(c$cont, B_None);
}

$R B_ProcessD__create_processG_local(B_Process self, $Cont c$cont) {
    pin_actor_affinity();

    if (self->cmd->length == 0) {
        char errmsg[1024] = "Failed to spawn process '<empty command>': empty command";
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }

    // The command, working directory and environment go to uv_spawn as C
    // strings, which end at a NUL byte. They are all converted before anything
    // is set up, so that one with a NUL in it is reported like a failed spawn
    // and leaves no half-made process.
    char **args = (char **)acton_malloc((self->cmd->length + 1) * sizeof(char *));
    for (int64_t i = 0; i < self->cmd->length; i++) {
        args[i] = (char *)actStrToCString(self->cmd->data[i], NULL);
        if (!args[i])
            return process_start_error(self, c$cont, "argument contains a NUL byte");
    }
    args[self->cmd->length] = NULL;

    const char *cwd = NULL;
    if (self->workdir != B_None) {
        cwd = actStrToCString(self->workdir, NULL);
        if (!cwd)
            return process_start_error(self, c$cont, "working directory contains a NUL byte");
    }

    char **env = NULL;
    if (self->new_env != B_None) {
        env = (char **)acton_calloc((self->new_env->numelements + 1), sizeof(char *));
        B_IteratorD_dict_items iter = $NEW(B_IteratorD_dict_items, self->new_env);
        B_tuple item;

        for (int64_t i = 0; i < self->new_env->numelements; i++) {
            $WORD next;
            iter->$class->__next__(iter, &next);
            item = (B_tuple)next;
            const char *key = actStrToCString((B_str)item->components[0], NULL);
            if (!key)
                return process_start_error(self, c$cont, "environment variable name contains a NUL byte");
            const char *value = actStrToCString((B_str)item->components[1], NULL);
            if (!value)
                return process_start_error(self, c$cont, "environment variable value contains a NUL byte");
            size_t env_size = strlen(key) + strlen(value) + 2;
            char *env_var = acton_malloc(env_size);
            snprintf(env_var, env_size, "%s=%s", key, value);
            env[i] = env_var;
        }
        env[self->new_env->numelements] = NULL;
    }

    // libuv writes into the uv pipes inside process_data and into req
    struct child_process_data *process_data = acton_malloc_rescanned(sizeof(struct child_process_data));
    process_data->process = self;
    process_data->on_stdout = self->on_stdout;
    process_data->on_stderr = self->on_stderr;
    process_data->terminate_slot = NULL;

    uv_process_options_t *options = acton_calloc(1, sizeof(uv_process_options_t));
    options->cwd = cwd;
    options->env = env;

    uv_process_t *req = acton_malloc_rescanned(sizeof(uv_process_t));
    ACTON_STORE(self, self->_p, req);

    req->data = process_data;

    uv_stdio_container_t process_stdio[3];
    options->stdio = process_stdio;
    child_stdio(&process_stdio[0], 0, self->inherit_stdin, &process_data->stdin_pipe, UV_READABLE_PIPE, process_data);
    child_stdio(&process_stdio[1], 1, self->inherit_stdout, &process_data->stdout_pipe, UV_WRITABLE_PIPE, process_data);
    child_stdio(&process_stdio[2], 2, self->inherit_stderr, &process_data->stderr_pipe, UV_WRITABLE_PIPE, process_data);
    options->stdio_count = 3;

    options->exit_cb = child_process_exit_handler;
    options->file = args[0];
    options->args = args;

    // The child writes to the same file as print, so what was printed before
    // it starts comes out before what the child writes
    if (self->inherit_stdout || self->inherit_stderr) {
        fflush(stdout);
        fflush(stderr);
    }

    int r = uv_spawn(get_uv_loop(), req, options);
    if (r != 0) {
        self->_p = NULL;
        uv_handle_t *process_handle = (uv_handle_t *)req;
        if (uv_handle_get_type(process_handle) != UV_UNKNOWN_HANDLE &&
            uv_is_closing(process_handle) == 0)
            io_close(process_handle);
        close_child_pipe(&process_data->stdin_pipe, self->inherit_stdin);
        close_child_pipe(&process_data->stdout_pipe, self->inherit_stdout);
        close_child_pipe(&process_data->stderr_pipe, self->inherit_stderr);

        char errmsg[1024];
        snprintf(errmsg, sizeof(errmsg), "Failed to spawn process '%s': ", args[0]);
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg));
        log_warn("%s", errmsg);
        $action2 f = ($action2)self->on_error;
        f->$class->__asyn__(f, self, actStrFromCStringCopy(errmsg));
        return $R_CONT(c$cont, B_None);
    }
    // The exit handler runs on this loop, after this returns, and frees the slot
    if (self->terminate_on_exit)
        process_data->terminate_slot = add_terminate_slot(req->pid);
    // TODO: do we need to do some magic to read any data produced before this
    // callback is installed?

    // The callback of an inherited stream gets None at once: this program
    // reads nothing from it
    if (self->inherit_stdout) {
        $action2 f = ($action2)self->on_stdout;
        f->$class->__asyn__(f, self, B_None);
    } else {
        uv_read_start((uv_stream_t *)&process_data->stdout_pipe, alloc_buffer, child_process_read_stdout);
    }
    if (self->inherit_stderr) {
        $action2 f = ($action2)self->on_stderr;
        f->$class->__asyn__(f, self, B_None);
    } else {
        uv_read_start((uv_stream_t *)&process_data->stderr_pipe, alloc_buffer, child_process_read_stderr);
    }

    return $R_CONT(c$cont, B_None);
}

$R B_ProcessD_done_writingG_local(B_Process self, $Cont c$cont) {
    uv_process_t *p = self->_p;
    if (p == NULL) {
        log_warn("Process is not running, ignoring done_writing request");
        return $R_CONT(c$cont, B_None);
    }
    if (self->inherit_stdin) {
        log_warn("Process stdin is inherited, ignoring done_writing request");
        return $R_CONT(c$cont, B_None);
    }

    struct child_process_data *process_data = (struct child_process_data *)p->data;
    uv_handle_t *stdin_handle = (uv_handle_t *)&process_data->stdin_pipe;
    // Ensure stdin is closed properly. stdin might be closed already from
    // child_process_exit_handler, so check if it's closing first
    if (uv_is_closing(stdin_handle) == 0)
        io_close(stdin_handle);
    return $R_CONT(c$cont, B_None);
}

$R B_ProcessD_pidG_local(B_Process self, $Cont c$cont) {
    uv_process_t *p = self->_p;
    if (p == NULL) {
        log_warn("Process is not running, ignoring PID request");
        return $R_CONT(c$cont, B_None);
    }

    return $R_CONT(c$cont, (B_atom)toB_int(p->pid));
}

$R B_ProcessD_signalG_local(B_Process self, $Cont c$cont, int64_t signal) {
    uv_process_t *p = self->_p;
    if (p == NULL) {
        log_warn("Process is not running, ignoring signal request");
        return $R_CONT(c$cont, B_None);
    }

    uv_process_kill(p, (int)signal);
    return $R_CONT(c$cont, B_None);
}

static void child_process_write_cb(uv_write_t *req, int status) {
    io_request_free(req);
    // UV_ECANCELED: stdin was closed with the write still queued
    if (status < 0 && status != UV_ECANCELED)
        log_warn("Error writing to stdin of process: %s", uv_strerror(status));
}

$R B_ProcessD_writeG_local(B_Process self, $Cont c$cont, B_bytes data) {
    uv_process_t *p = self->_p;
    if (p == NULL) {
        log_warn("Process is not running, ignoring write request");
        return $R_CONT(c$cont, B_None);
    }
    if (self->inherit_stdin) {
        log_warn("Process stdin is inherited, ignoring write request");
        return $R_CONT(c$cont, B_None);
    }

    B_bytes flat = actBytesFlat(data);
    struct child_process_data *process_data = (struct child_process_data *)p->data;
    uv_stream_t *stdin_handle = (uv_stream_t *)&process_data->stdin_pipe;

    int r = io_stream_write(stdin_handle, (char *)flat->bytes, flat->nbytes, self, child_process_write_cb);
    if (r != 0) {
        char errmsg[1024] = "Error writing to stdin of process: ";
        uv_strerror_r(r, errmsg + strlen(errmsg), sizeof(errmsg) - strlen(errmsg));
        log_warn("%s", errmsg);
    }

    return $R_CONT(c$cont, B_None);
}

B_str B_actorid() {
    B_Actor a = GET_SELF();
    return $FORMAT("%" PRId64, a->$globkey);
}
