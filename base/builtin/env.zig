// Env and what it holds, but for env.process (process.zig) and env.rts
// (env_rts.zig): Stdio, which writes stdout and stderr, reads stdin and sets
// and describes the terminal, EnvVar, the environment variables, and
// EnvRandom, secure randomness. And WorldCap.
//
// __builtin__.h, which the compiler generates from __builtin__.act, and
// env.h declare what this file exports. ../c_checks.zig checks the mirrors
// of the libuv, terminal and console structs against their headers, and the
// terminal structs and flags of Zig against those of C.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("common.zig");
const int = @import("int.zig");
const tuple = @import("tuple.zig");
const boolean = @import("bool.zig");
const function = @import("function.zig");

const Word = common.Word;
const Class = common.Class;
const Str = common.Str;
const Cont = function.Cont;
const Action = function.Action;
const R = function.R;
const NoneType = common.Opaque("struct B_NoneType");
const Bool = boolean.Bool;
const File = common.Opaque("FILE");
pub const Loop = common.Opaque("uv_loop_t");
pub const Handle = common.Opaque("uv_handle_t");
pub const Stream = common.Opaque("uv_stream_t");
const Tty = common.Opaque("uv_tty_t");
pub const Pipe = common.Opaque("uv_pipe_t");
pub const Tcp = common.Opaque("uv_tcp_t");

const windows = builtin.os.tag == .windows;

// uv_fs_t in uv.h, which Zig reads through functions of libuv
pub const FsReq = extern struct {
    words: [if (windows) 57 else 55]u64,

    pub const c_type = "uv_fs_t";
};

// uv_os_sock_t in uv.h
pub const OsSock = if (windows) usize else c_int;

// The values of C constants
pub const c_values = .{
    .{ "UV_EOF", uv_eof },
    .{ "UV_ENOMEM", uv_enomem },
    .{ "UV_ENOENT", uv_enoent },
    .{ "UV_ENOBUFS", uv_enobufs },
    .{ "UV_UNKNOWN_HANDLE", @intFromEnum(HandleType.unknown) },
    .{ "UV_PROCESS", @intFromEnum(HandleType.process) },
    .{ "UV_FILE", @intFromEnum(HandleType.file) },
    .{ "UV_TTY", @intFromEnum(HandleType.tty) },
    .{ "UV_NAMED_PIPE", @intFromEnum(HandleType.named_pipe) },
    .{ "UV_TCP", @intFromEnum(HandleType.tcp) },
    .{ "UV_TIMER", @intFromEnum(HandleType.timer) },
    .{ "UV_UDP", @intFromEnum(HandleType.udp) },
    .{ "LOG_ERROR", log_error_level },
    .{ "B_WorldCapG_GCKIND", @intFromEnum(common.kindOf(WorldCap)) },
} ++ term.c_values;

// What this file uses of C
pub const c = struct {
    pub extern var B_WorldCapG_methods: Class;
    pub extern var B_ValueErrorG_methods: Class;
    pub extern var B_OSErrorG_methods: Class;
    pub extern var return_val: c_int;
    pub extern fn rts_shutdown() void;
    pub extern fn pin_actor_affinity() void;
    pub extern fn get_uv_loop() *Loop;
    pub extern fn alloc_buffer(handle: *Handle, size: usize, buf: *UvBuf) void;
    pub extern fn io_close(handle: *Handle) void;
    pub extern fn log_log(level: c_int, file: [*:0]const u8, line: c_int, fmt: [*:0]const u8, ...) void;
    pub extern fn acton_malloc_rescanned(size: usize) ?*anyopaque;
    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn free(p: ?*anyopaque) void;
    pub extern fn isatty(fd: c_int) c_int;
    pub extern fn fwrite(ptr: *const anyopaque, size: usize, n: usize, stream: *File) usize;

    pub extern fn actStrRead(s: *Str, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn actBytesRead(b: *Bytes, copy: *volatile ?[*]u8) [*]const u8;
    pub extern fn actBytesCopyTo(dst: [*]u8, b: *Bytes) void;
    pub extern fn actBytesFromCStringCopy(s: [*:0]const u8) *Bytes;
    pub extern fn actBytesFromCStringLengthCopy(s: [*]const c_char, len: i64) *Bytes;

    pub extern fn uv_strerror(err: c_int) [*:0]const u8;
    pub extern fn uv_os_getenv(name: [*:0]const u8, buffer: [*:0]u8, size: *usize) c_int;
    pub extern fn uv_os_setenv(name: [*:0]const u8, value: [*:0]const u8) c_int;
    pub extern fn uv_os_unsetenv(name: [*:0]const u8) c_int;
    pub extern fn uv_guess_handle(file: c_int) HandleType;
    pub extern fn uv_handle_size(t: HandleType) usize;
    pub extern fn uv_tty_init(loop: *Loop, tty: *Tty, fd: c_int, readable: c_int) c_int;
    pub extern fn uv_pipe_init(loop: *Loop, pipe: *Pipe, ipc: c_int) c_int;
    pub extern fn uv_pipe_open(pipe: *Pipe, file: c_int) c_int;
    pub extern fn uv_tcp_init(loop: *Loop, tcp: *Tcp) c_int;
    pub extern fn uv_tcp_open(tcp: *Tcp, sock: OsSock) c_int;
    pub extern fn uv_read_start(stream: *Stream, alloc_cb: *const fn (*Handle, usize, *UvBuf) callconv(.c) void, read_cb: *const fn (*Stream, isize, *const UvBuf) callconv(.c) void) c_int;
    pub extern fn uv_buf_init(base: ?[*]c_char, len: c_uint) UvBuf;
    pub extern fn uv_fs_read(loop: *Loop, req: *FsReq, file: c_int, bufs: [*]const UvBuf, nbufs: c_uint, offset: i64, cb: *const fn (*FsReq) callconv(.c) void) c_int;
    pub extern fn uv_fs_get_result(req: *const FsReq) isize;
    pub extern fn uv_fs_req_cleanup(req: *FsReq) void;
};

// The start of struct B_bytes in bytes.h
pub const Bytes = extern struct {
    class: *Class,
    nbytes: i64,

    pub const c_start = "struct B_bytes";
};

// Stdio ///////////////////////////////////////////////////////////////////////

// stdout and stderr of C
const streams = @import("builtin_functions.zig").streams;

// A value is written with one fwrite, so that a node is not interleaved with
// output from other threads; a node is copied into one buffer first.
fn writeStr(to_stderr: bool, s: *Str) void {
    var copy: ?[*]u8 = null;
    const p = c.actStrRead(s, &copy);
    _ = c.fwrite(p, 1, @intCast(s.nbytes), streams.get(to_stderr));
    c.free(copy);
}

fn writeBytes(to_stderr: bool, b: *Bytes) void {
    var copy: ?[*]u8 = null;
    const p = c.actBytesRead(b, &copy);
    _ = c.fwrite(p, 1, @intCast(b.nbytes), streams.get(to_stderr));
    c.free(copy);
}

// struct B_Stdio in the generated __builtin__.h, which Zig only points to
pub const Stdio = opaque {
    pub const c_name = "struct B_Stdio";

    pub fn outG_local(_: *Stdio, cont: ?*Cont, s: *Str) callconv(.c) R {
        writeStr(false, s);
        return R.proceed(cont, null);
    }

    pub fn errG_local(_: *Stdio, cont: ?*Cont, s: *Str) callconv(.c) R {
        writeStr(true, s);
        return R.proceed(cont, null);
    }

    pub fn outbG_local(_: *Stdio, cont: ?*Cont, b: *Bytes) callconv(.c) R {
        writeBytes(false, b);
        return R.proceed(cont, null);
    }

    pub fn errbG_local(_: *Stdio, cont: ?*Cont, b: *Bytes) callconv(.c) R {
        writeBytes(true, b);
        return R.proceed(cont, null);
    }

    pub fn stdin_is_ttyG_local(_: *Stdio, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, boolean.box(c.isatty(0) != 0));
    }

    pub fn stdout_is_ttyG_local(_: *Stdio, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, boolean.box(c.isatty(1) != 0));
    }

    pub fn stderr_is_ttyG_local(_: *Stdio, cont: ?*Cont) callconv(.c) R {
        return R.proceed(cont, boolean.box(c.isatty(2) != 0));
    }

    pub fn set_stdinG_local(_: *Stdio, cont: ?*Cont, canonical: ?*Bool, echo: ?*Bool, raw: ?*Bool) callconv(.c) R {
        term.setStdin(canonical, echo, raw);
        return R.proceed(cont, null);
    }

    // A terminal that reports no size gives 0 columns and 0 rows, like a new
    // pseudo terminal.
    pub fn term_sizeG_local(_: *Stdio, cont: ?*Cont) callconv(.c) R {
        var columns: i64 = 0;
        var rows: i64 = 0;
        term.size(&columns, &rows);
        if (columns <= 0 or rows <= 0) return R.proceed(cont, null);
        return R.proceed(cont, tuple.make(&.{ int.boxed(columns), int.boxed(rows) }));
    }

    pub fn _install_stdin_bytesG_local(_: *Stdio, cont: ?*Cont, cb: *Action) callconv(.c) R {
        stdin_cb = cb;
        if (stdin_reading) return R.proceed(cont, null);
        // This should be the only call in Stdio that uses the libuv loop, so it
        // is safe to pin affinity here (and not earlier).
        c.pin_actor_affinity();
        const r = startStdin(c.get_uv_loop());
        if (r < 0) {
            c.log_log(log_error_level, @src().file, line(@src()), "Unable to read stdin: %s", c.uv_strerror(r));
            endStdin();
        }
        return R.proceed(cont, null);
    }
};

fn isTrue(b: *Bool) bool {
    return b.val;
}

// The terminal: the settings of stdin and the size of the terminal, and what
// C has of them
const term = if (windows) struct {
    const w = std.os.windows;

    // CONSOLE_SCREEN_BUFFER_INFO of wincon.h, by the members of its COORD
    // and SMALL_RECT members
    const ScreenBufferInfo = extern struct {
        size_x: i16,
        size_y: i16,
        cursor_x: i16,
        cursor_y: i16,
        attributes: u16,
        left: i16,
        top: i16,
        right: i16,
        bottom: i16,
        max_x: i16,
        max_y: i16,
    };

    extern "kernel32" fn GetStdHandle(handle: w.DWORD) callconv(.winapi) ?w.HANDLE;
    extern "kernel32" fn GetConsoleScreenBufferInfo(console: ?w.HANDLE, info: *ScreenBufferInfo) callconv(.winapi) c_int;

    const std_output_handle: w.DWORD = @bitCast(@as(i32, -11));

    const c_values = .{
        .{ "sizeof(CONSOLE_SCREEN_BUFFER_INFO)", @sizeOf(ScreenBufferInfo) },
        .{ "offsetof(CONSOLE_SCREEN_BUFFER_INFO, wAttributes)", @offsetOf(ScreenBufferInfo, "attributes") },
        .{ "offsetof(CONSOLE_SCREEN_BUFFER_INFO, srWindow)", @offsetOf(ScreenBufferInfo, "left") },
        .{ "STD_OUTPUT_HANDLE == (DWORD)" ++ std.fmt.comptimePrint("{d}", .{std_output_handle}), 1 },
    };

    fn setStdin(_: ?*Bool, _: ?*Bool, _: ?*Bool) void {}

    // The size of the visible window of the console, not of its scrollback
    // buffer
    fn size(columns: *i64, rows: *i64) void {
        var info: ScreenBufferInfo = undefined;
        if (GetConsoleScreenBufferInfo(GetStdHandle(std_output_handle), &info) != 0) {
            columns.* = @as(i64, info.right) - info.left + 1;
            rows.* = @as(i64, info.bottom) - info.top + 1;
        }
    }
} else struct {
    // struct termios of the C library. On Linux, Zig has the struct of the
    // kernel, which is shorter than that of glibc and musl.
    const Termios = if (builtin.os.tag == .linux) extern struct {
        iflag: std.c.tc_iflag_t,
        oflag: std.c.tc_oflag_t,
        cflag: std.c.tc_cflag_t,
        lflag: std.c.tc_lflag_t,
        line: u8,
        cc: [32]u8,
        ispeed: c_uint,
        ospeed: c_uint,
    } else std.c.termios;
    const Winsize = std.c.winsize;

    // Defined in rts.c, off Windows only
    extern var stdin_attr_changed: bool;
    extern fn tcgetattr(fd: c_int, attr: *Termios) c_int;
    extern fn tcsetattr(fd: c_int, action: c_int, attr: *const Termios) c_int;
    extern fn ioctl(fd: c_int, request: c_ulong, ...) c_int;

    const tcsanow = @intFromEnum(std.c.TCSA.NOW);
    const tiocgwinsz = std.c.T.IOCGWINSZ;

    // The bits of a field of Termios, as an integer
    fn bits(flags: anytype) u64 {
        return @as(@Int(.unsigned, @bitSizeOf(@TypeOf(flags))), @bitCast(flags));
    }

    // The termios structs and flags of Zig are those of C
    const c_values = .{
        .{ "sizeof(struct termios)", @sizeOf(Termios) },
        .{ "offsetof(struct termios, c_iflag)", @offsetOf(Termios, "iflag") },
        .{ "offsetof(struct termios, c_cflag)", @offsetOf(Termios, "cflag") },
        .{ "offsetof(struct termios, c_lflag)", @offsetOf(Termios, "lflag") },
        .{ "offsetof(struct termios, c_cc)", @offsetOf(Termios, "cc") },
        .{ "NCCS", @typeInfo(@FieldType(Termios, "cc")).array.len },
        .{ "sizeof(((struct termios *)0)->c_lflag)", @sizeOf(std.c.tc_lflag_t) },
        .{ "BRKINT", bits(std.c.tc_iflag_t{ .BRKINT = true }) },
        .{ "ICRNL", bits(std.c.tc_iflag_t{ .ICRNL = true }) },
        .{ "IGNCR", bits(std.c.tc_iflag_t{ .IGNCR = true }) },
        .{ "INLCR", bits(std.c.tc_iflag_t{ .INLCR = true }) },
        .{ "INPCK", bits(std.c.tc_iflag_t{ .INPCK = true }) },
        .{ "ISTRIP", bits(std.c.tc_iflag_t{ .ISTRIP = true }) },
        .{ "IXON", bits(std.c.tc_iflag_t{ .IXON = true }) },
        .{ "CSIZE", bits(std.c.tc_cflag_t{ .CSIZE = .CS8 }) },
        .{ "CS8", bits(std.c.tc_cflag_t{ .CSIZE = .CS8 }) },
        .{ "ECHO", bits(std.c.tc_lflag_t{ .ECHO = true }) },
        .{ "ICANON", bits(std.c.tc_lflag_t{ .ICANON = true }) },
        .{ "IEXTEN", bits(std.c.tc_lflag_t{ .IEXTEN = true }) },
        .{ "ISIG", bits(std.c.tc_lflag_t{ .ISIG = true }) },
        .{ "VMIN", @intFromEnum(std.c.V.MIN) },
        .{ "VTIME", @intFromEnum(std.c.V.TIME) },
        .{ "TCSANOW", tcsanow },
        .{ "TIOCGWINSZ", tiocgwinsz },
        .{ "sizeof(struct winsize)", @sizeOf(Winsize) },
        .{ "offsetof(struct winsize, ws_row)", @offsetOf(Winsize, "row") },
        .{ "offsetof(struct winsize, ws_col)", @offsetOf(Winsize, "col") },
    };

    // While stdin is in raw mode, stdin_raw is set and stdin_cooked_attr
    // holds the settings from before raw mode, which set_stdin(raw=False)
    // puts back. Only the Stdio actor reads and writes them.
    var stdin_raw = false;
    var stdin_cooked_attr: Termios = undefined;

    // Raw mode, like UV_TTY_MODE_RAW of libuv: every byte is passed on as it
    // arrives, without echo, signals (ISIG: ^C ^Z ^\), flow control (IXON:
    // ^S ^Q), literal next and delayed suspend (IEXTEN: ^V, and ^Y on macOS)
    // or CR to NL mapping. The output flags are not changed, so OPOST and
    // ONLCR keep turning "\n" into CR LF.
    fn makeRaw(attr: *Termios) void {
        attr.iflag.BRKINT = false;
        attr.iflag.ICRNL = false;
        attr.iflag.IGNCR = false;
        attr.iflag.INLCR = false;
        attr.iflag.INPCK = false;
        attr.iflag.ISTRIP = false;
        attr.iflag.IXON = false;
        attr.cflag.CSIZE = .CS8;
        attr.lflag.ECHO = false;
        attr.lflag.ICANON = false;
        attr.lflag.IEXTEN = false;
        attr.lflag.ISIG = false;
        attr.cc[@intFromEnum(std.c.V.MIN)] = 1;
        attr.cc[@intFromEnum(std.c.V.TIME)] = 0;
    }

    fn setStdin(canonical: ?*Bool, echo: ?*Bool, raw: ?*Bool) void {
        var attr: Termios = undefined;
        if (tcgetattr(0, &attr) != 0) return;

        if (raw) |r| {
            if (isTrue(r)) {
                if (!stdin_raw) stdin_cooked_attr = attr;
                stdin_raw = true;
                makeRaw(&attr);
            } else if (stdin_raw) {
                stdin_raw = false;
                attr = stdin_cooked_attr;
            }
        }
        if (canonical) |b| attr.lflag.ICANON = isTrue(b);
        if (echo) |b| attr.lflag.ECHO = isTrue(b);

        stdin_attr_changed = true;
        _ = tcsetattr(0, tcsanow, &attr);
    }

    fn size(columns: *i64, rows: *i64) void {
        var ws: Winsize = undefined;
        if (ioctl(1, tiocgwinsz, &ws) == 0) {
            columns.* = ws.col;
            rows.* = ws.row;
        }
    }
};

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
// to, so only that worker's thread reads and writes these, and get_uv_loop
// gives that loop in the callbacks. Static storage is a root for the
// collector, which keeps the callback alive.
var stdin_cb: ?*Action = null;
var stdin_reading = false;

// uv_buf_t in uv.h, whose members are in another order on Windows
pub const UvBuf = if (windows) extern struct {
    len: c_ulong,
    base: ?[*]u8,

    pub const c_name = "uv_buf_t";
} else extern struct {
    base: ?[*]u8,
    len: usize,

    pub const c_name = "uv_buf_t";
};

// uv_handle_type in uv.h, of the kinds that base uses
pub const HandleType = enum(c_uint) {
    unknown = 0,
    named_pipe = 7,
    process = 10,
    tcp = 12,
    timer = 13,
    tty = 14,
    udp = 15,
    file = 17,
    _,
};

pub const uv_eof = -4095;
const uv_enomem = if (windows) -4057 else -12;
const uv_enoent = if (windows) -4058 else -2;
const uv_enobufs = switch (builtin.os.tag) {
    .windows => -4060,
    .macos => -55,
    else => -105,
};

// LOG_ERROR in rts/log.h
const log_error_level = 4;

// The line of src, for log_log
fn line(comptime src: std.builtin.SourceLocation) c_int {
    return src.line;
}

// A regular file or a character device such as /dev/null is always readable,
// so libuv cannot poll it. uv_fs_read runs each read() on the libuv thread
// pool and then calls readStdinFile on the loop. libuv joins the thread pool
// at exit, so this is only for files where read() does not wait for input.
// The request is static: while read() runs, only the stack of a pool thread
// refers to it, and the collector does not scan those stacks.
const stdin_file_buf_size = 65536;
var stdin_file_req: FsReq = undefined;
// libc memory, since the kernel writes into it (see alloc_buffer)
var stdin_file_buf: ?[*]u8 = null;

fn deliverStdin(data: [*]const u8, nread: isize) void {
    const cb = stdin_cb.?;
    _ = cb.class.__asyn__.?(cb, c.actBytesFromCStringLengthCopy(@ptrCast(data), nread));
}

fn endStdin() void {
    stdin_reading = false;
    const cb = stdin_cb.?;
    _ = cb.class.__asyn__.?(cb, null);
}

fn readStdin(stream: *Stream, nread: isize, buf: *const UvBuf) callconv(.c) void {
    if (nread > 0) {
        deliverStdin(buf.base.?, nread);
    } else if (nread < 0) {
        if (nread != uv_eof)
            c.log_log(log_error_level, @src().file, line(@src()), "Error reading stdin: %s", c.uv_strerror(@intCast(nread)));
        c.io_close(@ptrCast(stream));
        endStdin();
    }
}

fn readStdinFileNext(loop: *Loop) c_int {
    const buf = c.uv_buf_init(@ptrCast(stdin_file_buf), stdin_file_buf_size);
    return c.uv_fs_read(loop, &stdin_file_req, 0, @ptrCast(&buf), 1, -1, readStdinFile);
}

fn readStdinFile(req: *FsReq) callconv(.c) void {
    const nread = c.uv_fs_get_result(req);
    c.uv_fs_req_cleanup(req);
    if (nread > 0) {
        deliverStdin(stdin_file_buf.?, nread);
        const r = readStdinFileNext(c.get_uv_loop());
        if (r == 0) return;
        c.log_log(log_error_level, @src().file, line(@src()), "Error reading stdin: %s", c.uv_strerror(r));
    } else if (nread < 0) {
        c.log_log(log_error_level, @src().file, line(@src()), "Error reading stdin: %s", c.uv_strerror(@intCast(nread)));
    }
    c.free(stdin_file_buf);
    stdin_file_buf = null;
    endStdin();
}

fn startStdinFile(loop: *Loop) c_int {
    stdin_file_buf = @ptrCast(c.malloc(stdin_file_buf_size) orelse return uv_enomem);
    const r = readStdinFileNext(loop);
    if (r < 0) {
        c.free(stdin_file_buf);
        stdin_file_buf = null;
        return r;
    }
    stdin_reading = true;
    return 0;
}

// A new handle of libuv, with 0 in every byte. libuv links it into the loop
// and writes pointers into it, so it is rescanned memory. io_close keeps a
// closed handle alive until libuv has closed it.
pub fn newHandle(comptime T: type, t: HandleType) *T {
    return @ptrCast(c.acton_malloc_rescanned(c.uv_handle_size(t)).?);
}

fn startStdin(loop: *Loop) c_int {
    const t = c.uv_guess_handle(0);
    var h: *Handle = undefined;
    var r: c_int = 0;
    switch (t) {
        .file => return startStdinFile(loop),
        .tty => {
            const tty = newHandle(Tty, t);
            h = @ptrCast(tty);
            r = c.uv_tty_init(loop, tty, 0, 1);
            if (r < 0) return r;
        },
        .named_pipe => {
            const pipe = newHandle(Pipe, t);
            h = @ptrCast(pipe);
            r = c.uv_pipe_init(loop, pipe, 0);
            if (r < 0) return r;
            r = c.uv_pipe_open(pipe, 0);
        },
        .tcp => {
            const tcp = newHandle(Tcp, t);
            h = @ptrCast(tcp);
            r = c.uv_tcp_init(loop, tcp);
            if (r < 0) return r;
            r = c.uv_tcp_open(tcp, 0);
        },
        else => {
            c.log_log(log_error_level, @src().file, line(@src()), "Unable to read stdin: it is not a terminal, pipe, TCP socket or file");
            endStdin();
            return 0;
        },
    }
    if (r == 0)
        r = c.uv_read_start(@ptrCast(h), c.alloc_buffer, readStdin);
    if (r < 0) {
        c.io_close(h);
        return r;
    }
    stdin_reading = true;
    return 0;
}

// Env /////////////////////////////////////////////////////////////////////////

// struct B_Env in the generated __builtin__.h, which Zig only points to
pub const Env = opaque {
    pub const c_name = "struct B_Env";

    pub fn exitG_local(_: *Env, cont: ?*Cont, n: i64) callconv(.c) R {
        c.return_val = @truncate(n);
        c.rts_shutdown();
        return R.proceed(cont, null);
    }
};

// struct B_EnvVar in the generated __builtin__.h, which Zig only points to.
// The functions of libuv for the environment are not thread safe, but all
// calls of them come from here, and the messages of the one EnvVar actor are
// handled one at a time.
pub const EnvVar = opaque {
    pub const c_name = "struct B_EnvVar";

    // b, the name or the value of a variable, as a C string. One with a NUL in
    // it raises rather than being cut short there.
    fn cString(b: *Bytes, comptime what: []const u8) [*:0]const u8 {
        const res = common.pointerFree(u8, @intCast(b.nbytes + 1));
        c.actBytesCopyTo(res.ptr, b);
        if (std.mem.indexOfScalar(u8, res[0 .. res.len - 1], 0) != null)
            common.raise(&c.B_ValueErrorG_methods, "environment variable " ++ what ++ " contains a NUL byte");
        res[res.len - 1] = 0;
        return @ptrCast(res.ptr);
    }

    // Raises RuntimeError if r, the result of libuv for the variable name, is
    // an error
    fn check(r: c_int, comptime doing: []const u8, name: [*:0]const u8) void {
        if (r < 0)
            common.raiseRuntimeError(common.c.@"$FORMAT"("Failed to " ++ doing ++ " the environment variable %s: %s", name, c.uv_strerror(r)));
    }

    pub fn getenvbG_local(_: *EnvVar, cont: ?*Cont, name: *Bytes) callconv(.c) R {
        const n = cString(name, "name");
        // Most values fit here
        var buf: [256]u8 = undefined;
        var value: [*]u8 = &buf;
        var size: usize = buf.len;
        var r = c.uv_os_getenv(n, @ptrCast(value), &size);
        if (r == uv_enoent) return R.proceed(cont, null);
        if (r == uv_enobufs) {
            // size is now the size that the value needs
            value = common.pointerFree(u8, size).ptr;
            r = c.uv_os_getenv(n, @ptrCast(value), &size);
        }
        check(r, "read", n);
        return R.proceed(cont, c.actBytesFromCStringCopy(@ptrCast(value)));
    }

    pub fn setenvbG_local(_: *EnvVar, cont: ?*Cont, name: *Bytes, value: *Bytes) callconv(.c) R {
        const n = cString(name, "name");
        check(c.uv_os_setenv(n, cString(value, "value")), "set", n);
        return R.proceed(cont, null);
    }

    pub fn unsetenvbG_local(_: *EnvVar, cont: ?*Cont, name: *Bytes) callconv(.c) R {
        const n = cString(name, "name");
        check(c.uv_os_unsetenv(n), "unset", n);
        return R.proceed(cont, null);
    }
};

// Secure randomness: each thread has its own ChaCha8 generator with forward
// secrecy, seeded on first use from the operating system through std.Io's
// randomSecure, which makes a syscall every time and has no weak fallback.
// The per-thread state avoids the global mutex that std.Io.random takes on
// threads that Zig did not start, which is all of ours.
const Csprng = std.Random.DefaultCsprng;
threadlocal var csprng: ?Csprng = null;

// struct B_EnvRandom in the generated __builtin__.h, which Zig only points to
pub const EnvRandom = opaque {
    pub const c_name = "struct B_EnvRandom";

    // Fills buf from the generator of the thread, or raises OSError if the
    // system cannot seed it, and then a later call tries to seed it again
    fn fill(buf: []u8) void {
        if (buf.len == 0) return;
        if (csprng == null) {
            var seed: [Csprng.secret_seed_length]u8 = undefined;
            const io = std.Io.Threaded.global_single_threaded.io();
            io.randomSecure(&seed) catch
                common.raise(&c.B_OSErrorG_methods, "Unable to get secure random bytes from the operating system");
            csprng = Csprng.init(seed);
            std.crypto.secureZero(u8, &seed);
        }
        csprng.?.fill(buf);
    }

    pub fn rand_u64(_: *EnvRandom) callconv(.c) u64 {
        var res: u64 = undefined;
        fill(std.mem.asBytes(&res));
        return res;
    }

    pub fn rand_bytes(_: *EnvRandom, n: i64) callconv(.c) *common.Bytes {
        if (n < 0)
            common.raiseValueError(common.c.@"$FORMAT"("rand_bytes: n must not be negative, got %lld", @as(c_longlong, n)));
        const res = common.newBytes(@intCast(n));
        fill(common.bytesBuffer(res));
        return res;
    }
};

// B_EnvRandom_fill in env.h: EnvRandom.fill for code outside base
fn envRandomFill(buf: *anyopaque, len: usize) callconv(.c) void {
    EnvRandom.fill(@as([*]u8, @ptrCast(buf))[0..len]);
}

// struct B_WorldCap in __builtin__.h
pub const WorldCap = extern struct {
    class: *Class,

    pub const c_name = "struct B_WorldCap";

    fn new() callconv(.c) *WorldCap {
        return common.cleared(WorldCap, common.kindOf(WorldCap), &c.B_WorldCapG_methods);
    }

    pub fn __init__(_: *WorldCap) callconv(.c) ?*NoneType {
        return null;
    }
};

// What this file exports
pub const c_exports = .{
    .{ "B_StdioD_outG_local", &Stdio.outG_local },
    .{ "B_StdioD_errG_local", &Stdio.errG_local },
    .{ "B_StdioD_outbG_local", &Stdio.outbG_local },
    .{ "B_StdioD_errbG_local", &Stdio.errbG_local },
    .{ "B_StdioD_stdin_is_ttyG_local", &Stdio.stdin_is_ttyG_local },
    .{ "B_StdioD_stdout_is_ttyG_local", &Stdio.stdout_is_ttyG_local },
    .{ "B_StdioD_stderr_is_ttyG_local", &Stdio.stderr_is_ttyG_local },
    .{ "B_StdioD_set_stdinG_local", &Stdio.set_stdinG_local },
    .{ "B_StdioD_term_sizeG_local", &Stdio.term_sizeG_local },
    .{ "B_StdioD__install_stdin_bytesG_local", &Stdio._install_stdin_bytesG_local },
    .{ "B_EnvD_exitG_local", &Env.exitG_local },
    .{ "B_EnvVarD_getenvbG_local", &EnvVar.getenvbG_local },
    .{ "B_EnvVarD_setenvbG_local", &EnvVar.setenvbG_local },
    .{ "B_EnvVarD_unsetenvbG_local", &EnvVar.unsetenvbG_local },
    .{ "B_EnvRandomD_rand_u64", &EnvRandom.rand_u64 },
    .{ "B_EnvRandomD_rand_bytes", &EnvRandom.rand_bytes },
    .{ "B_EnvRandom_fill", &envRandomFill },
    .{ "B_WorldCapG_new", &WorldCap.new },
    .{ "B_WorldCapD___init__", &WorldCap.__init__ },
};

comptime {
    common.exportAll(@This());
}
