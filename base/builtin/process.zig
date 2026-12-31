// The child processes of env.process: the native parts of the actor Process
// in __builtin__.act, on the uv_process_t and pipes of libuv
//
// A Process runs on the loop of the worker that it is pinned to, and so do
// the callbacks here.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("common.zig");
const dict = @import("dict.zig");
const env = @import("env.zig");
const function = @import("function.zig");
const int = @import("int.zig");
const streams = @import("builtin_functions.zig").streams;
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Str = common.Str;
const Bytes = common.Bytes;
const Cont = function.Cont;
const Action = function.Action;
const R = function.R;
const Loop = env.Loop;
const Handle = env.Handle;
const Stream = env.Stream;
const Pipe = env.Pipe;
const UvBuf = env.UvBuf;
const Msg = common.Opaque("struct B_Msg");
const File = common.Opaque("FILE");
const WriteReq = common.Opaque("uv_write_t");

const windows = builtin.os.tag == .windows;

// uv_process_t in uv.h, which Zig reads through functions of libuv
const Handler = common.Opaque("uv_process_t");

// uv_stdio_container_t in uv.h: what a file descriptor of the child is
const Container = extern struct {
    flags: c_uint,
    data: extern union {
        stream: *Stream,
        fd: c_int,
    },

    pub const c_name = "uv_stdio_container_t";
};

// uv_process_options_t in uv.h
const Options = extern struct {
    exit_cb: *const fn (*Handler, i64, c_int) callconv(.c) void,
    file: ?[*:0]const u8,
    args: [*]?[*:0]const u8,
    env: ?[*]?[*:0]const u8,
    cwd: ?[*:0]const u8,
    flags: c_uint = 0,
    stdio_count: c_int,
    stdio: [*]Container,
    uid: Id = 0,
    gid: Id = 0,

    // uv_uid_t and uv_gid_t in uv.h
    const Id = if (windows) u8 else c_uint;

    pub const c_name = "uv_process_options_t";
};

// uv_stdio_flags in uv.h
const uv_create_pipe = 0x01;
const uv_inherit_fd = 0x02;
const uv_readable_pipe = 0x10;
const uv_writable_pipe = 0x20;

const uv_ecanceled = switch (builtin.os.tag) {
    .windows => -4081,
    .macos => -89,
    else => -125,
};

const sigterm = 15;

// LOG_WARN in rts/log.h
const log_warn = 3;

pub const c_values = .{
    .{ "UV_CREATE_PIPE", uv_create_pipe },
    .{ "UV_INHERIT_FD", uv_inherit_fd },
    .{ "UV_READABLE_PIPE", uv_readable_pipe },
    .{ "UV_WRITABLE_PIPE", uv_writable_pipe },
    .{ "UV_ECANCELED", uv_ecanceled },
    .{ "SIGTERM", sigterm },
    .{ "LOG_WARN", log_warn },
};

pub const c = struct {
    pub extern fn get_uv_loop() *Loop;
    pub extern fn pin_actor_affinity() void;
    pub extern fn log_log(level: c_int, file: [*:0]const u8, line: c_int, fmt: [*:0]const u8, ...) void;
    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn fflush(stream: *File) c_int;
    pub extern fn actStrToCString(s: *Str, nul_error: ?*common.Opaque("struct B_ValueError")) ?[*:0]const u8;
    pub extern fn actStrFlatten(s: *Str) *Str;
    pub extern fn actBytesFromCStringLengthCopy(s: [*]const c_char, len: i64) *Bytes;
    pub extern fn B_ProcessD__report_exit(self: *Process, exit_code: i64, term_signal: i64) ?*Msg;

    pub extern fn alloc_buffer(handle: *Handle, size: usize, buf: *UvBuf) void;
    pub extern fn io_close(handle: *Handle) void;
    pub extern fn io_request_free(request: *anyopaque) void;
    pub extern fn io_stream_write(stream: *Stream, data: [*]c_char, len: usize, owner: *anyopaque, cb: *const fn (*WriteReq, c_int) callconv(.c) void) c_int;

    pub extern fn uv_strerror(err: c_int) [*:0]const u8;
    pub extern fn uv_handle_get_data(handle: *const Handle) ?*anyopaque;
    pub extern fn uv_handle_set_data(handle: *Handle, data: ?*anyopaque) void;
    pub extern fn uv_handle_get_type(handle: *const Handle) env.HandleType;
    pub extern fn uv_is_closing(handle: *const Handle) c_int;
    pub extern fn uv_pipe_init(loop: *Loop, pipe: *Pipe, ipc: c_int) c_int;
    pub extern fn uv_read_start(stream: *Stream, alloc_cb: *const fn (*Handle, usize, *UvBuf) callconv(.c) void, read_cb: *const fn (*Stream, isize, *const UvBuf) callconv(.c) void) c_int;
    pub extern fn uv_spawn(loop: *Loop, handle: *Handler, options: *const Options) c_int;
    pub extern fn uv_process_get_pid(handle: *const Handler) c_int;
    pub extern fn uv_process_kill(handle: *Handler, signum: c_int) c_int;
    pub extern fn uv_kill(pid: c_int, signum: c_int) c_int;
};

const Src = std.builtin.SourceLocation;

fn warn(src: Src, message: [*:0]const u8) void {
    c.log_log(log_warn, src.file, @intCast(src.line), "%s", message);
}

// The children to terminate at exit ///////////////////////////////////////////

// A place for a child started with terminate_on_exit
const TerminateSlot = struct {
    // The pid of the child, or 0 when the slot is free
    pid: c_int,
    next: ?*TerminateSlot,
};

// Only grows and never frees a slot, so signal handlers can read it without a
// lock
var terminate_slots: ?*TerminateSlot = null;

// Puts pid in the first free slot, or in a new one
fn addTerminateSlot(pid: c_int) ?*TerminateSlot {
    var slot = @atomicLoad(?*TerminateSlot, &terminate_slots, .seq_cst);
    while (slot) |s| : (slot = s.next) {
        if (@cmpxchgStrong(c_int, &s.pid, 0, pid, .seq_cst, .seq_cst) == null) return s;
    }
    const s: *TerminateSlot = @ptrCast(@alignCast(c.malloc(@sizeOf(TerminateSlot)) orelse {
        c.log_log(log_warn, @src().file, @src().line, "Out of memory, process %d will not get SIGTERM at exit", pid);
        return null;
    }));
    s.* = .{ .pid = pid, .next = @atomicLoad(?*TerminateSlot, &terminate_slots, .seq_cst) };
    while (@cmpxchgWeak(?*TerminateSlot, &terminate_slots, s.next, s, .seq_cst, .seq_cst)) |head| s.next = head;
    return s;
}

// Sends SIGTERM to the children started with terminate_on_exit that still
// run. It uses only atomic loads and kill, so signal handlers can call it.
fn terminateChildProcesses() callconv(.c) void {
    var slot = @atomicLoad(?*TerminateSlot, &terminate_slots, .seq_cst);
    while (slot) |s| : (slot = s.next) {
        const pid = @atomicLoad(c_int, &s.pid, .seq_cst);
        if (pid > 0) _ = c.uv_kill(pid, sigterm);
    }
}

// A running child /////////////////////////////////////////////////////////////

// What the callbacks know of a child: the data of its uv_process_t and of its
// pipes. A stream that the child inherits has no pipe.
const Child = struct {
    process: *Process,
    on_stdout: *Action,
    on_stderr: *Action,
    stdin: ?*Pipe,
    stdout: ?*Pipe,
    stderr: ?*Pipe,
    terminate_slot: ?*TerminateSlot,

    fn of(handle: anytype) *Child {
        return @ptrCast(@alignCast(c.uv_handle_get_data(@ptrCast(handle)).?));
    }

    fn newPipe(inherit: bool) ?*Pipe {
        if (inherit) return null;
        const pipe = env.newHandle(Pipe, .named_pipe);
        _ = c.uv_pipe_init(c.get_uv_loop(), pipe, 0);
        return pipe;
    }

    // What file descriptor fd of the child is: pipe, which this program reads
    // or writes, or file descriptor fd of this program
    fn container(self: *Child, fd: c_int, pipe: ?*Pipe, flags: c_uint) Container {
        const p = pipe orelse return .{ .flags = uv_inherit_fd, .data = .{ .fd = fd } };
        c.uv_handle_set_data(@ptrCast(p), self);
        return .{ .flags = uv_create_pipe | flags, .data = .{ .stream = @ptrCast(p) } };
    }

    // Closes pipe, unless it is closing already: stdin might be closed from
    // done_writing
    fn closePipe(pipe: ?*Pipe) void {
        const handle: *Handle = @ptrCast(pipe orelse return);
        if (c.uv_is_closing(handle) == 0) c.io_close(handle);
    }

    fn exited(handle: *Handler, exit_status: i64, term_signal: c_int) callconv(.c) void {
        const self = of(handle);
        if (self.terminate_slot) |s| @atomicStore(c_int, &s.pid, 0, .seq_cst);
        closePipe(self.stdin);
        c.io_close(@ptrCast(handle));

        const process = self.process;
        process._p = null;

        // What the event loop sends goes out at once, while what actor code
        // sends waits until the actor's message ends. _create_process sends
        // the None of an inherited stdout or stderr as actor code, so on_exit
        // goes out from the Process actor, which handles _report_exit only
        // after the message that started the process.
        _ = c.B_ProcessD__report_exit(process, exit_status, term_signal);
    }

    // Passes what is read from the pipe of the stream name to the action
    // on_<name>, and None when the stream ends
    fn Reader(comptime name: [:0]const u8) type {
        return struct {
            fn read(stream: *Stream, nread: isize, buf: *const UvBuf) callconv(.c) void {
                const self = of(stream);
                const on_data = @field(self, "on_" ++ name);
                if (nread > 0) {
                    _ = on_data.call2(self.process, c.actBytesFromCStringLengthCopy(@ptrCast(buf.base.?), nread));
                } else if (nread == env.uv_eof) {
                    c.io_close(@ptrCast(stream));
                    _ = on_data.call2(self.process, null);
                } else if (nread < 0) {
                    warn(@src(), "Error reading from " ++ name);
                }
            }
        };
    }

    // Starts to read the stream name. The action of an inherited stream gets
    // None at once: this program reads nothing from it.
    fn startReading(self: *Child, comptime name: [:0]const u8) void {
        if (@field(self, name)) |pipe| {
            _ = c.uv_read_start(@ptrCast(pipe), c.alloc_buffer, Reader(name).read);
        } else {
            _ = @field(self, "on_" ++ name).call2(self.process, null);
        }
    }

    fn written(req: *WriteReq, status: c_int) callconv(.c) void {
        c.io_request_free(req);
        // UV_ECANCELED: stdin was closed with the write still queued
        if (status < 0 and status != uv_ecanceled)
            c.log_log(log_warn, @src().file, @src().line, "Error writing to stdin of process: %s", c.uv_strerror(status));
    }
};

// s, a str, as a C string, or null if there is a NUL in it
fn cString(s: Word) ?[*:0]const u8 {
    return c.actStrToCString(@ptrCast(@alignCast(s.?)), null);
}

// The actor ///////////////////////////////////////////////////////////////////

// struct B_Process in the generated __builtin__.h
pub const Process = extern struct {
    actor: common.ActorFields,
    envcap: Word,
    vars: Word,
    cmd: *common.List,
    on_stdout: *Action,
    on_stderr: *Action,
    on_exit: *Action,
    on_error: *Action,
    workdir: ?*Str,
    env: ?*dict.Dict,
    // Null when the process does not run
    _p: ?*Handler,
    new_env: ?*dict.Dict,
    timeout: Word,
    terminate_on_exit: bool,
    inherit_stdin: bool,
    inherit_stdout: bool,
    inherit_stderr: bool,

    pub const c_name = "struct B_Process";
    pub const c_fields = .{ .actor = "" };

    pub fn aidG_local(self: *Process, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, int.boxed(self.actor.globkey));
    }

    pub fn _report_exitG_local(self: *Process, cont: ?*Cont, exit_code: i64, term_signal: i64) callconv(.c) R {
        _ = self.on_exit.call3(self, int.boxed(exit_code), int.boxed(term_signal));
        return R.proceed(cont, null);
    }

    // Reports through on_error that the process name did not start
    fn notStarted(self: *Process, cont: ?*Cont, name: []const u8, reason: [*:0]const u8) R {
        const message = common.c.@"$FORMAT"("Failed to spawn process '%.*s': %s", @as(c_int, @intCast(name.len)), name.ptr, reason);
        c.log_log(log_warn, @src().file, @src().line, "%.*s", @as(c_int, @intCast(message.nbytes)), message.bytes);
        _ = self.on_error.call2(self, message);
        return R.proceed(cont, null);
    }

    // notStarted for a command, working directory or environment with a NUL
    // in it, with the command name up to any NUL
    fn hasNul(self: *Process, cont: ?*Cont, reason: [*:0]const u8) R {
        const name = c.actStrFlatten(@ptrCast(@alignCast(self.cmd.elements()[0])));
        const bytes = name.bytes.?[0..@intCast(name.nbytes)];
        return self.notStarted(cont, bytes[0 .. std.mem.indexOfScalar(u8, bytes, 0) orelse bytes.len], reason);
    }

    pub fn _create_processG_local(self: *Process, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();

        const cmd = self.cmd.elements();
        if (cmd.len == 0) return self.notStarted(cont, "<empty command>", "empty command");

        // The command, working directory and environment go to uv_spawn as C
        // strings, which end at a NUL. They are all converted before anything
        // is set up, so that one with a NUL in it is reported like a failed
        // spawn and leaves no half-made process.
        const args: [*]?[*:0]const u8 = @ptrCast(common.elems(cmd.len + 1).ptr);
        for (cmd, args[0..cmd.len]) |s, *arg|
            arg.* = cString(s) orelse return self.hasNul(cont, "argument contains a NUL byte");

        const cwd = if (self.workdir) |s|
            cString(s) orelse return self.hasNul(cont, "working directory contains a NUL byte")
        else
            null;

        var variables: ?[*]?[*:0]const u8 = null;
        if (self.new_env) |d| {
            variables = @ptrCast(common.elems(@intCast(d.val.numelements + 1)).ptr);
            var n: usize = 0;
            for (d.val.entries()) |*e| {
                if (e.isDeleted()) continue;
                const key = cString(e.key) orelse return self.hasNul(cont, "environment variable name contains a NUL byte");
                const value = cString(e.value) orelse return self.hasNul(cont, "environment variable value contains a NUL byte");
                variables.?[n] = joined(key, value);
                n += 1;
            }
        }

        const handler = env.newHandle(Handler, .process);
        const stdin = Child.newPipe(self.inherit_stdin);
        const stdout = Child.newPipe(self.inherit_stdout);
        const stderr = Child.newPipe(self.inherit_stderr);
        const child = common.alloc(Child);
        child.* = .{
            .process = self,
            .on_stdout = self.on_stdout,
            .on_stderr = self.on_stderr,
            .stdin = stdin,
            .stdout = stdout,
            .stderr = stderr,
            .terminate_slot = null,
        };
        _ = common.keep(child);
        c.uv_handle_set_data(@ptrCast(handler), child);
        wbar.store(&self._p, handler);

        var stdio = [_]Container{
            child.container(0, stdin, uv_readable_pipe),
            child.container(1, stdout, uv_writable_pipe),
            child.container(2, stderr, uv_writable_pipe),
        };
        const options: Options = .{
            .exit_cb = Child.exited,
            .file = args[0],
            .args = args,
            .env = variables,
            .cwd = cwd,
            .stdio_count = stdio.len,
            .stdio = &stdio,
        };

        // The child writes to the same file as print, so what was printed
        // before it starts comes out before what the child writes
        if (self.inherit_stdout or self.inherit_stderr) {
            _ = c.fflush(streams.get(false));
            _ = c.fflush(streams.get(true));
        }

        const r = c.uv_spawn(c.get_uv_loop(), handler, &options);
        if (r != 0) {
            self._p = null;
            const handle: *Handle = @ptrCast(handler);
            if (c.uv_handle_get_type(handle) != .unknown and c.uv_is_closing(handle) == 0) c.io_close(handle);
            Child.closePipe(stdin);
            Child.closePipe(stdout);
            Child.closePipe(stderr);
            return self.notStarted(cont, std.mem.span(args[0].?), c.uv_strerror(r));
        }
        // The exit handler runs on this loop, after this returns, and frees
        // the slot
        if (self.terminate_on_exit) child.terminate_slot = addTerminateSlot(c.uv_process_get_pid(handler));
        // TODO: do we need to do some magic to read any data produced before
        // this callback is installed?
        child.startReading("stdout");
        child.startReading("stderr");
        return R.proceed(cont, null);
    }

    // The stdin of the process for request, or null with a warning if the
    // process does not run or inherits stdin
    fn stdinFor(self: *Process, comptime request: []const u8) ?*Pipe {
        const handler = self._p orelse {
            warn(@src(), "Process is not running, ignoring " ++ request ++ " request");
            return null;
        };
        return Child.of(handler).stdin orelse {
            warn(@src(), "Process stdin is inherited, ignoring " ++ request ++ " request");
            return null;
        };
    }

    pub fn done_writingG_local(self: *Process, cont: ?*Cont) callconv(.c) R {
        // stdin might be closed already, by the exit of the process
        Child.closePipe(self.stdinFor("done_writing"));
        return R.proceed(cont, null);
    }

    pub fn pidG_local(self: *Process, cont: ?*Cont) callconv(.c) R {
        const handler = self._p orelse {
            warn(@src(), "Process is not running, ignoring PID request");
            return R.proceed(cont, null);
        };
        return R.proceed(cont, int.boxed(@as(i64, c.uv_process_get_pid(handler))));
    }

    pub fn signalG_local(self: *Process, cont: ?*Cont, signum: i64) callconv(.c) R {
        if (self._p) |handler| {
            _ = c.uv_process_kill(handler, @truncate(signum));
        } else {
            warn(@src(), "Process is not running, ignoring signal request");
        }
        return R.proceed(cont, null);
    }

    pub fn writeG_local(self: *Process, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        const stdin = self.stdinFor("write") orelse return R.proceed(cont, null);
        const flat = common.bytesData(data);
        const r = c.io_stream_write(@ptrCast(stdin), @ptrCast(@constCast(flat.ptr)), flat.len, self, Child.written);
        if (r != 0)
            c.log_log(log_warn, @src().file, @src().line, "Error writing to stdin of process: %s", c.uv_strerror(r));
        return R.proceed(cont, null);
    }
};

// key=value as a C string
fn joined(key: [*:0]const u8, value: [*:0]const u8) [*:0]const u8 {
    const k = std.mem.span(key);
    const v = std.mem.span(value);
    const buf = common.pointerFree(u8, k.len + v.len + 2);
    return (std.fmt.bufPrintSentinel(buf, "{s}={s}", .{ k, v }, 0) catch unreachable).ptr;
}

pub const c_exports = .{
    .{ "terminate_child_processes", &terminateChildProcesses },
    .{ "B_ProcessD_aidG_local", &Process.aidG_local },
    .{ "B_ProcessD__create_processG_local", &Process._create_processG_local },
    .{ "B_ProcessD__report_exitG_local", &Process._report_exitG_local },
    .{ "B_ProcessD_done_writingG_local", &Process.done_writingG_local },
    .{ "B_ProcessD_pidG_local", &Process.pidG_local },
    .{ "B_ProcessD_signalG_local", &Process.signalG_local },
    .{ "B_ProcessD_writeG_local", &Process.writeG_local },
};

comptime {
    common.exportAll(@This());
}
