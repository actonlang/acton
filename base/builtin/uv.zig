// libuv: the types, error codes and kinds of handle that base uses, and the
// functions that several of its files call. ../c_checks.zig checks them
// against uv.h.

const std = @import("std");
const builtin = @import("builtin");
const common = @import("common.zig");

const windows = builtin.os.tag == .windows;

pub const Loop = common.Opaque("uv_loop_t");
pub const Handle = common.Opaque("uv_handle_t");
pub const Stream = common.Opaque("uv_stream_t");
pub const Pipe = common.Opaque("uv_pipe_t");
pub const Tcp = common.Opaque("uv_tcp_t");
pub const Timer = common.Opaque("uv_timer_t");
pub const Write = common.Opaque("uv_write_t");

// uv_fs_t, which Zig reads through functions of libuv
pub const FsReq = extern struct {
    words: [if (windows) 57 else 55]u64,

    pub const c_type = "uv_fs_t";
};

// uv_buf_t, whose members are in another order on Windows
pub const Buf = if (windows) extern struct {
    len: c_ulong,
    base: ?[*]u8,

    pub const c_name = "uv_buf_t";
} else extern struct {
    base: ?[*]u8,
    len: usize,

    pub const c_name = "uv_buf_t";
};

// uv_os_sock_t
pub const OsSock = if (windows) usize else c_int;

// uv_handle_type, of the kinds that base uses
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

// The error codes: those of the system, negated, but on Windows codes of
// libuv's own
pub const eof = -4095;
pub const eai_noname = -3008;
pub const e2big = code("2BIG", -4093);
pub const eaddrinuse = code("ADDRINUSE", -4091);
pub const eafnosupport = code("AFNOSUPPORT", -4089);
pub const ecanceled = code("CANCELED", -4081);
pub const econnaborted = code("CONNABORTED", -4079);
pub const eexist = code("EXIST", -4075);
pub const einval = code("INVAL", -4071);
pub const emsgsize = code("MSGSIZE", -4065);
pub const enobufs = code("NOBUFS", -4060);
pub const enoent = code("NOENT", -4058);
pub const enomem = code("NOMEM", -4057);

fn code(comptime name: []const u8, comptime on_windows: c_int) c_int {
    return if (windows) on_windows else -@as(c_int, @intFromEnum(@field(std.c.E, name)));
}

pub const c_values = .{
    .{ "UV_UNKNOWN_HANDLE", @intFromEnum(HandleType.unknown) },
    .{ "UV_NAMED_PIPE", @intFromEnum(HandleType.named_pipe) },
    .{ "UV_PROCESS", @intFromEnum(HandleType.process) },
    .{ "UV_TCP", @intFromEnum(HandleType.tcp) },
    .{ "UV_TIMER", @intFromEnum(HandleType.timer) },
    .{ "UV_TTY", @intFromEnum(HandleType.tty) },
    .{ "UV_UDP", @intFromEnum(HandleType.udp) },
    .{ "UV_FILE", @intFromEnum(HandleType.file) },
    .{ "UV_EOF", eof },
    .{ "UV_EAI_NONAME", eai_noname },
    .{ "UV_E2BIG", e2big },
    .{ "UV_EADDRINUSE", eaddrinuse },
    .{ "UV_EAFNOSUPPORT", eafnosupport },
    .{ "UV_ECANCELED", ecanceled },
    .{ "UV_ECONNABORTED", econnaborted },
    .{ "UV_EEXIST", eexist },
    .{ "UV_EINVAL", einval },
    .{ "UV_EMSGSIZE", emsgsize },
    .{ "UV_ENOBUFS", enobufs },
    .{ "UV_ENOENT", enoent },
    .{ "UV_ENOMEM", enomem },
};

pub const AllocCb = fn (*Handle, usize, *Buf) callconv(.c) void;
pub const ReadCb = fn (*Stream, isize, *const Buf) callconv(.c) void;
pub const WriteCb = fn (*Write, c_int) callconv(.c) void;
pub const TimerCb = fn (*Timer) callconv(.c) void;
pub const FsCb = fn (*FsReq) callconv(.c) void;

// What several files use of libuv
pub const c = struct {
    pub extern fn uv_strerror(err: c_int) [*:0]const u8;
    pub extern fn uv_sleep(msec: c_uint) void;
    pub extern fn uv_handle_size(t: HandleType) usize;
    pub extern fn uv_handle_get_type(handle: *const Handle) HandleType;
    pub extern fn uv_handle_get_data(handle: *const Handle) ?*anyopaque;
    pub extern fn uv_handle_set_data(handle: *Handle, data: ?*anyopaque) void;
    pub extern fn uv_is_closing(handle: *const Handle) c_int;
    pub extern fn uv_pipe_init(loop: *Loop, pipe: *Pipe, ipc: c_int) c_int;
    pub extern fn uv_tcp_init(loop: *Loop, tcp: *Tcp) c_int;
    pub extern fn uv_read_start(stream: *Stream, alloc_cb: *const AllocCb, read_cb: *const ReadCb) c_int;
    pub extern fn uv_timer_init(loop: *Loop, timer: *Timer) c_int;
    pub extern fn uv_timer_start(timer: *Timer, cb: *const TimerCb, timeout: u64, repeat: u64) c_int;
    pub extern fn uv_fs_read(loop: *Loop, req: *FsReq, file: c_int, bufs: [*]const Buf, nbufs: c_uint, offset: i64, cb: ?*const FsCb) c_int;
    pub extern fn uv_fs_req_cleanup(req: *FsReq) void;
};
