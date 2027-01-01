// The native parts of net.act: DNS lookups and the UDP, TCP and TLS actors, on
// libuv and tlsuv
//
// An actor with a socket is pinned to a worker thread. Its handle is in the
// loop of that thread, and the callbacks here run in the loop.
//
// A handle of UDP or TCP lies on the collector's heap, from env.newHandle, and
// its data is the actor, which it keeps alive. The streams of tlsuv lie in
// malloc memory, which the collector does not scan. Their pointer to the actor
// keeps nothing alive, so it is cleared before the actor lets go of its stream.

const std = @import("std");
const builtin = @import("builtin");
const Bool = @import("../builtin/bool.zig").Bool;
const common = @import("../builtin/common.zig");
const env = @import("../builtin/env.zig");
const function = @import("../builtin/function.zig");
const int = @import("../builtin/int.zig");
const wbar = @import("../rts/wbar.zig");

const Word = common.Word;
const Str = common.Str;
const Bytes = common.Bytes;
const List = common.List;
const Action = function.Action;
const Cont = function.Cont;
const R = function.R;
const Loop = env.Loop;
const Handle = env.Handle;
const Stream = env.Stream;
const Tcp = env.Tcp;
const UvBuf = env.UvBuf;
const OsSock = env.OsSock;
const Msg = common.Opaque("struct B_Msg");
const NoneType = common.Opaque("struct B_NoneType");
const Udp = common.Opaque("uv_udp_t");
const Timer = common.Opaque("uv_timer_t");
const GetAddrInfo = common.Opaque("uv_getaddrinfo_t");
const Shutdown = common.Opaque("uv_shutdown_t");
const UdpSend = common.Opaque("uv_udp_send_t");
const Write = common.Opaque("uv_write_t");
const Req = common.Opaque("uv_req_t");
const ListenConnectCap = common.Opaque("struct netQ__TCPListenConnectCap");

const windows = builtin.os.tag == .windows;
const macos = builtin.os.tag == .macos;

const af_inet = 2;
const af_inet6 = switch (builtin.os.tag) {
    .windows => 23,
    .macos => 30,
    else => 10,
};
const sock_stream = 1;
const sock_dgram = 2;
const ipproto_tcp = 6;
const ipproto_udp = 17;
const ipproto_ipv6 = 41;
const ipv6_v6only = if (windows or macos) 27 else 26;
const ai_v4mapped = if (windows or macos) 0x800 else 0x8;
// AI_DEFAULT of macOS without AI_V4MAPPED_CFG
const ai_addrconfig = 0x400;

// The error of libuv for a system error, which is its number, negated, but on
// Windows one of libuv's own
fn uvError(comptime name: []const u8, comptime number_on_windows: c_int) c_int {
    return if (windows) number_on_windows else -@as(c_int, @intFromEnum(@field(std.c.E, name)));
}
const uv_e2big = uvError("2BIG", -4093);
const uv_eaddrinuse = uvError("ADDRINUSE", -4091);
const uv_eafnosupport = uvError("AFNOSUPPORT", -4089);
const uv_ecanceled = uvError("CANCELED", -4081);
const uv_econnaborted = uvError("CONNABORTED", -4079);
const uv_einval = uvError("INVAL", -4071);
const uv_emsgsize = uvError("MSGSIZE", -4065);
const uv_enomem = uvError("NOMEM", -4057);
const uv_eai_noname = -3008;
const uv_eof = env.uv_eof;

// uv_req_type in uv.h, of the kinds that are used here
const ReqType = enum(c_uint) {
    connect = 2,
    write = 3,
    shutdown = 4,
    udp_send = 5,
    getaddrinfo = 8,
};

// The levels of rts/log.h
const Level = enum(c_int) { debug = 1, warn = 3 };

pub const c_include =
    \\#include <tlsuv/tlsuv.h>
    \\#ifndef _WIN32
    \\#include <netdb.h>
    \\#include <netinet/in.h>
    \\#endif
;

pub const c_values = .{
    .{ "AF_INET", af_inet },
    .{ "AF_INET6", af_inet6 },
    .{ "SOCK_STREAM", sock_stream },
    .{ "SOCK_DGRAM", sock_dgram },
    .{ "IPPROTO_TCP", ipproto_tcp },
    .{ "IPPROTO_UDP", ipproto_udp },
    .{ "IPPROTO_IPV6", ipproto_ipv6 },
    .{ "IPV6_V6ONLY", ipv6_v6only },
    .{ "AI_V4MAPPED", ai_v4mapped },
    .{ "UV_E2BIG", uv_e2big },
    .{ "UV_EADDRINUSE", uv_eaddrinuse },
    .{ "UV_EAFNOSUPPORT", uv_eafnosupport },
    .{ "UV_ECANCELED", uv_ecanceled },
    .{ "UV_ECONNABORTED", uv_econnaborted },
    .{ "UV_EINVAL", uv_einval },
    .{ "UV_EMSGSIZE", uv_emsgsize },
    .{ "UV_ENOMEM", uv_enomem },
    .{ "UV_EAI_NONAME", uv_eai_noname },
    .{ "UV_CONNECT", @intFromEnum(ReqType.connect) },
    .{ "UV_WRITE", @intFromEnum(ReqType.write) },
    .{ "UV_SHUTDOWN", @intFromEnum(ReqType.shutdown) },
    .{ "UV_UDP_SEND", @intFromEnum(ReqType.udp_send) },
    .{ "UV_GETADDRINFO", @intFromEnum(ReqType.getaddrinfo) },
    .{ "UV_IF_NAMESIZE", zone_size },
    .{ "LOG_DEBUG", @intFromEnum(Level.debug) },
    .{ "LOG_WARN", @intFromEnum(Level.warn) },
    .{ "IO_MAX_BUF_LEN", max_piece },
    .{ "sizeof(struct sockaddr_storage)", @sizeOf(Address) },
    .{ "TLSUV_CERT_MISSING", cert_missing },
    .{ "TLSUV_CERT_SKIP_VERIFY", cert_skip_verify },
    .{ "TLSUV_CERT_NAME_MISMATCH", cert_name_mismatch },
    .{ "TLSUV_CERT_NOT_TRUSTED", cert_not_trusted },
    .{ "TLSUV_CERT_EXPIRED", cert_expired },
    .{ "TLSUV_CERT_FUTURE", cert_future },
    .{ "TLSUV_CERT_REVOKED", cert_revoked },
    .{ "TLSUV_CERT_KEY_USAGE", cert_key_usage },
    .{ "TLSUV_CERT_BAD_KEY", cert_bad_key },
    .{ "TLSUV_CERT_OTHER", cert_other },
} ++ if (macos) .{.{ "(AI_DEFAULT & ~AI_V4MAPPED_CFG)", ai_addrconfig }} else .{};

// What this file uses of C
pub const c = struct {
    const AllocCb = fn (*Handle, usize, *UvBuf) callconv(.c) void;
    const ReadCb = fn (*Stream, isize, *const UvBuf) callconv(.c) void;
    const WriteCb = fn (*Write, c_int) callconv(.c) void;
    const ConnectCb = fn (*Connect, c_int) callconv(.c) void;
    const CloseCb = fn (*Handle) callconv(.c) void;

    pub extern fn get_uv_loop() *Loop;
    pub extern fn get_wtid() c_int;
    pub extern fn pin_actor_affinity() void;
    pub extern fn set_actor_affinity(worker: c_int) void;
    pub extern fn log_log(level: c_int, file: [*:0]const u8, line: c_int, fmt: [*:0]const u8, ...) void;
    pub extern fn malloc(size: usize) ?*anyopaque;
    pub extern fn free(ptr: ?*anyopaque) void;
    pub extern fn GC_malloc_uncollectable(size: usize) ?*anyopaque;
    pub extern fn GC_free(ptr: ?*anyopaque) void;

    pub extern fn alloc_buffer(handle: *Handle, size: usize, buf: *UvBuf) void;
    pub extern fn io_close(handle: *Handle) void;
    pub extern fn io_close_reset(handle: *Tcp) void;
    pub extern fn io_request_alloc(size: usize, owner: Word, handle: ?*anyopaque, value: Word) ?*anyopaque;
    pub extern fn io_request_free(request: ?*anyopaque) void;
    pub extern fn io_stream_write(stream: *Stream, data: [*]c_char, len: usize, owner: *anyopaque, cb: *const WriteCb) c_int;

    pub extern fn actStrToCString(s: *Str, nul_error: ?*common.Opaque("struct B_ValueError")) ?[*:0]const u8;
    pub extern fn actStrFromCStringCopy(s: [*:0]const u8) *Str;
    pub extern fn actBytesFromCStringLengthCopy(s: [*]const c_char, len: i64) *Bytes;
    pub extern fn actBytesCopyTo(dst: [*]u8, b: *Bytes) void;

    pub extern fn netQ_UDPConnectionD__udp_connected(self: *UDPConnection) ?*Msg;
    pub extern fn netQ_UDPConnectionD__udp_failed(self: *UDPConnection, err: i64, errmsg: *Str) ?*Msg;
    pub extern fn netQ_TCPConnectionD__tcp_failed(self: *TCPConnection, sockfamily: i64, sock: ?*anyopaque, err: i64, errmsg: *Str) ?*Msg;
    pub extern fn netQ_TCPConnectionD__connected4(self: *TCPConnection, sock: ?*anyopaque) ?*Msg;
    pub extern fn netQ_TCPConnectionD__connected6(self: *TCPConnection, sock: ?*anyopaque) ?*Msg;
    pub extern fn netQ_TCPListenerD__accept_failed(self: *TCPListener, code: i64, reason: *Str) ?*Msg;
    pub extern fn netQ_TLSListenerD__accept_failed(self: *TLSListener, code: i64, reason: *Str, address: *Str, port: i64) ?*Msg;
    pub extern fn netQ_TLSListenerD__handshake_failed(self: *TLSListener, reason: *Str, address: *Str, port: i64, timed_out: bool, alert: i64, flags: i64) ?*Msg;
    pub extern fn netQ_TCPListenerD_create_tcp_listen_connection(self: *TCPListener, cap: ?*ListenConnectCap, client: *anyopaque, worker_id: i64) ?*Msg;
    pub extern fn netQ_TLSListenerD_create_tls_listen_connection(self: *TLSListener, cap: ?*ListenConnectCap, stream: *anyopaque, tls_owner: *anyopaque, worker_id: i64) ?*Msg;
    pub extern fn netQ_TLSConnectionD__tls_connected(self: *TLSConnection, attempt: i64) ?*Msg;
    pub extern fn netQ_TLSConnectionD__tls_failed(self: *TLSConnection, attempt: i64, sockfamily: i64, err: i64, errmsg: *Str) ?*Msg;

    pub extern fn uv_strerror(err: c_int) [*:0]const u8;
    pub extern fn uv_translate_sys_error(err: c_int) c_int;
    pub extern fn uv_handle_size(t: env.HandleType) usize;
    pub extern fn uv_handle_get_type(handle: *const Handle) env.HandleType;
    pub extern fn uv_handle_get_data(handle: *const Handle) ?*anyopaque;
    pub extern fn uv_handle_set_data(handle: *Handle, data: ?*anyopaque) void;
    pub extern fn uv_is_closing(handle: *const Handle) c_int;
    pub extern fn uv_close(handle: *Handle, cb: *const CloseCb) void;
    pub extern fn uv_fileno(handle: *const Handle, fd: *OsFd) c_int;
    pub extern fn uv_recv_buffer_size(handle: *Handle, value: *c_int) c_int;
    pub extern fn uv_req_size(t: ReqType) usize;
    pub extern fn uv_req_get_data(req: *const Req) ?*anyopaque;
    pub extern fn uv_req_set_data(req: *Req, data: ?*anyopaque) void;

    pub extern fn uv_ip4_addr(ip: [*:0]const u8, port: c_int, addr: *Ip4) c_int;
    pub extern fn uv_ip6_addr(ip: [*:0]const u8, port: c_int, addr: *Ip6) c_int;
    pub extern fn uv_ip_name(addr: *const Sockaddr, dst: [*]c_char, size: usize) c_int;
    pub extern fn uv_if_indextoname(index: c_uint, buf: [*]c_char, size: *usize) c_int;
    pub extern fn uv_getaddrinfo(loop: *Loop, req: *GetAddrInfo, cb: *const fn (*GetAddrInfo, c_int, ?*AddrInfo) callconv(.c) void, node: [*:0]const u8, service: ?[*:0]const u8, hints: *const AddrInfo) c_int;
    pub extern fn uv_freeaddrinfo(ai: ?*AddrInfo) void;

    pub extern fn uv_udp_init(loop: *Loop, udp: *Udp) c_int;
    pub extern fn uv_udp_init_ex(loop: *Loop, udp: *Udp, flags: c_uint) c_int;
    pub extern fn uv_udp_bind(udp: *Udp, addr: *const Sockaddr, flags: c_uint) c_int;
    pub extern fn uv_udp_connect(udp: *Udp, addr: *const Sockaddr) c_int;
    pub extern fn uv_udp_getsockname(udp: *const Udp, name: *Sockaddr, len: *c_int) c_int;
    pub extern fn uv_udp_send(req: *UdpSend, udp: *Udp, bufs: [*]const UvBuf, nbufs: c_uint, addr: ?*const Sockaddr, cb: *const fn (*UdpSend, c_int) callconv(.c) void) c_int;
    pub extern fn uv_udp_recv_start(udp: *Udp, alloc_cb: *const AllocCb, recv_cb: *const fn (*Udp, isize, *const UvBuf, ?*const Sockaddr, c_uint) callconv(.c) void) c_int;
    pub extern fn uv_udp_recv_stop(udp: *Udp) c_int;

    pub extern fn uv_tcp_init(loop: *Loop, tcp: *Tcp) c_int;
    pub extern fn uv_tcp_bind(tcp: *Tcp, addr: *const Sockaddr, flags: c_uint) c_int;
    pub extern fn uv_tcp_connect(req: *Connect, tcp: *Tcp, addr: *const Sockaddr, cb: *const ConnectCb) c_int;
    pub extern fn uv_tcp_getsockname(tcp: *const Tcp, name: *Sockaddr, len: *c_int) c_int;
    pub extern fn uv_tcp_getpeername(tcp: *const Tcp, name: *Sockaddr, len: *c_int) c_int;
    pub extern fn uv_listen(stream: *Stream, backlog: c_int, cb: *const fn (*Stream, c_int) callconv(.c) void) c_int;
    pub extern fn uv_accept(server: *Stream, client: *Stream) c_int;
    pub extern fn uv_read_start(stream: *Stream, alloc_cb: *const AllocCb, read_cb: *const ReadCb) c_int;
    pub extern fn uv_read_stop(stream: *Stream) c_int;
    pub extern fn uv_shutdown(req: *Shutdown, stream: *Stream, cb: *const fn (*Shutdown, c_int) callconv(.c) void) c_int;

    pub extern fn uv_timer_init(loop: *Loop, timer: *Timer) c_int;
    pub extern fn uv_timer_start(timer: *Timer, cb: *const fn (*Timer) callconv(.c) void, timeout: u64, repeat: u64) c_int;

    pub extern fn default_tls_context(ca: ?[*]const c_char, ca_len: usize) ?*TlsContext;
    pub extern fn tlsuv_stream_init(loop: *Loop, stream: *TlsStream, tls: ?*TlsContext) c_int;
    pub extern fn tlsuv_stream_set_server(stream: *TlsStream, is_server: c_int) void;
    pub extern fn tlsuv_stream_set_protocols(stream: *TlsStream, n: c_int, protocols: [*]?[*:0]const u8) c_int;
    pub extern fn tlsuv_stream_get_protocol(stream: *TlsStream) ?[*:0]const u8;
    pub extern fn tlsuv_stream_set_hostname(stream: *TlsStream, host: ?[*:0]const u8) c_int;
    pub extern fn tlsuv_stream_connect(req: *Connect, stream: *TlsStream, host: [*:0]const u8, port: c_int, cb: *const ConnectCb) c_int;
    pub extern fn tlsuv_stream_open(req: *Connect, stream: *TlsStream, fd: OsSock, cb: *const ConnectCb) c_int;
    pub extern fn tlsuv_stream_read_start(stream: *TlsStream, alloc_cb: *const AllocCb, read_cb: *const ReadCb) c_int;
    pub extern fn tlsuv_stream_read_stop(stream: *TlsStream) c_int;
    pub extern fn tlsuv_stream_write(req: *Write, stream: *TlsStream, buf: *UvBuf, cb: *const WriteCb) c_int;
    pub extern fn tlsuv_stream_close(stream: *TlsStream, cb: *const CloseCb) c_int;
    pub extern fn tlsuv_stream_get_error(stream: *const TlsStream) ?[*:0]const u8;
};

// The socket functions of the system, for what libuv has no function for. They
// are not in c, as winsock2.h declares them as imports from a DLL, which the
// prototypes of the check are not. socklen_t is an int here, as it is on
// Windows and as libuv has it.
const sockets = struct {
    extern fn getsockname(sock: OsSock, name: *Sockaddr, len: *c_int) c_int;
    extern fn getpeername(sock: OsSock, name: *Sockaddr, len: *c_int) c_int;

    // Not on Windows
    extern fn socket(family: c_int, kind: c_int, protocol: c_int) c_int;
    extern fn bind(sock: c_int, name: *const Sockaddr, len: c_int) c_int;
    extern fn getsockopt(sock: c_int, level: c_int, option: c_int, value: *c_int, len: *c_int) c_int;
    extern fn setsockopt(sock: c_int, level: c_int, option: c_int, value: *const c_int, len: c_int) c_int;
    extern fn if_nametoindex(name: [*:0]const u8) c_uint;
    extern fn dup(fd: c_int) c_int;
    extern fn close(fd: c_int) c_int;
    const errno = if (macos) __error else __errno_location;
    extern fn __error() *c_int;
    extern fn __errno_location() *c_int;

    // On Windows
    extern fn closesocket(sock: OsSock) c_int;
    extern fn GetCurrentProcessId() u32;
    extern fn WSAGetLastError() c_int;
    extern fn WSADuplicateSocketA(sock: OsSock, process: u32, info: *ProtocolInfo) c_int;
    extern fn WSASocketA(family: c_int, kind: c_int, protocol: c_int, info: *ProtocolInfo, group: c_uint, flags: u32) OsSock;

    // WSAPROTOCOL_INFOA in winsock2.h
    const ProtocolInfo = [93]u32;
    const from_protocol_info = -1;
    const wsa_flag_overlapped = 0x01;
    const invalid_socket = std.math.maxInt(OsSock);
};

// uv_os_fd_t in uv.h
const OsFd = if (windows) *anyopaque else c_int;

// The error of libuv for errno
fn sysError() c_int {
    return c.uv_translate_sys_error(sockets.errno().*);
}

// What the actors report //////////////////////////////////////////////////////

const Src = std.builtin.SourceLocation;
const format = common.c.@"$FORMAT";

fn log(src: Src, level: Level, text: *Str) void {
    c.log_log(@intFromEnum(level), src.file, @intCast(src.line), "%.*s", @as(c_int, @intCast(text.nbytes)), text.bytes);
}

// Logs text, and calls callback, if there is one, with actor and text
fn report(src: Src, level: Level, callback: ?*Action, actor: *anyopaque, text: *Str) void {
    log(src, level, text);
    if (callback) |f| _ = f.call2(actor, text);
}

// Calls callback, if there is one, with actor and "resume": a restore from the
// database brought the actor back, without its socket
fn reportResume(callback: ?*Action, actor: *anyopaque) void {
    if (callback) |f| _ = f.call2(actor, c.actStrFromCStringCopy("resume"));
}

// text as a C string for a message, null if there is a NUL in it
fn cString(text: *Str) ?[*:0]const u8 {
    return c.actStrToCString(text, null);
}

// address and port as a C string for a message: 192.0.2.1:161 or
// [2001:db8::1]:161
fn addressPort(address: [*:0]const u8, port: i64) [*:0]const u8 {
    const colon = std.mem.indexOfScalar(u8, std.mem.span(address), ':') != null;
    return cString(format(if (colon) "[%s]:%lld" else "%s:%lld", address, @as(c_longlong, port))).?;
}

// Addresses ///////////////////////////////////////////////////////////////////

// The longest text of an IPv6 address without a zone, with its NUL
const max_ip = 46;
// The longest name of an interface, with its NUL
const zone_size = 17;

// The start of struct sockaddr_in and struct sockaddr_in6, whose members have
// names that start with prefix
fn Family(comptime prefix: []const u8) type {
    return if (macos) extern struct {
        len: u8,
        family: u8,

        pub const c_fields = .{ .len = prefix ++ "_len", .family = prefix ++ "_family" };
    } else extern struct {
        family: u16,

        pub const c_fields = .{ .family = prefix ++ "_family" };
    };
}

const Ip4 = extern struct {
    start: Family("sin"),
    // In network byte order
    port: u16,
    addr: [4]u8 align(4),
    zero: [8]u8,

    pub const c_name = "struct sockaddr_in";
    pub const c_fields = .{ .start = "", .port = "sin_port", .addr = "sin_addr", .zero = "sin_zero" };
};

const Ip6 = extern struct {
    start: Family("sin6"),
    // In network byte order
    port: u16,
    flowinfo: u32,
    addr: [16]u8,
    scope_id: u32,

    pub const c_name = "struct sockaddr_in6";
    pub const c_fields = .{ .start = "", .port = "sin6_port", .flowinfo = "sin6_flowinfo", .addr = "sin6_addr", .scope_id = "sin6_scope_id" };
};

// An address with a port, a struct sockaddr_in or a struct sockaddr_in6
const Sockaddr = opaque {
    pub const c_name = "struct sockaddr";

    fn ip4(self: *const Sockaddr) *const Ip4 {
        return @ptrCast(@alignCast(self));
    }

    fn ip6(self: *const Sockaddr) *const Ip6 {
        return @ptrCast(@alignCast(self));
    }

    fn family(self: *const Sockaddr) c_int {
        return self.ip4().start.family;
    }

    // The address as text, or null if it is neither IPv4 nor IPv6. An IPv6
    // address with a scope, such as a link-local address, has its zone:
    // fe80::1%eth0.
    fn text(self: *const Sockaddr) ?*Str {
        var ip: [max_ip]c_char = undefined;
        if (c.uv_ip_name(self, &ip, ip.len) != 0) return null;
        if (self.family() == af_inet6 and self.ip6().scope_id != 0) {
            var zone: [zone_size]c_char = undefined;
            var len: usize = zone.len;
            const index = self.ip6().scope_id;
            return if (c.uv_if_indextoname(index, &zone, &len) == 0)
                format("%s%%%s", &ip, &zone)
            else
                format("%s%%%u", &ip, index);
        }
        return c.actStrFromCStringCopy(@ptrCast(&ip));
    }

    fn endpoint(self: *const Sockaddr) ?Endpoint {
        // The port is at the same place in both structs
        return .{ .address = self.text() orelse return null, .port = std.mem.bigToNative(u16, self.ip4().port) };
    }
};

// One end of a socket
const Endpoint = struct {
    address: *Str,
    port: i64,

    // The end at address, or "" and 0 if there is none
    fn of(address: ?Address) Endpoint {
        if (address) |a| if (a.any().endpoint()) |e| return e;
        return .{ .address = c.actStrFromCStringCopy(""), .port = 0 };
    }
};

// Keeps address, that of the socket of actor, for its method endpoint or
// endpoints
fn setLocal(actor: anytype, address: ?Address) void {
    const end: Endpoint = .of(address);
    wbar.store(&actor._local_address, end.address);
    actor._local_port = end.port;
}

fn setRemote(actor: anytype, address: ?Address) void {
    const end: Endpoint = .of(address);
    wbar.store(&actor._remote_address, end.address);
    actor._remote_port = end.port;
}

// Room for any address, as struct sockaddr_storage is in C
const Address = extern union {
    ip4: Ip4,
    ip6: Ip6,
    storage: [16]u64,

    fn any(self: *const Address) *const Sockaddr {
        return @ptrCast(self);
    }

    // The unspecified address of family, 0.0.0.0 or ::
    fn unspecified(family: c_int, port: i64) Address {
        var a: Address = .{ .storage = @splat(0) };
        const r = if (family == af_inet)
            c.uv_ip4_addr("0.0.0.0", @truncate(port), &a.ip4)
        else
            c.uv_ip6_addr("::", @truncate(port), &a.ip6);
        std.debug.assert(r == 0);
        return a;
    }

    // The IPv4 or IPv6 address that text gives, or null if it gives none. An
    // IPv6 address can have a zone, the name or the index of an interface:
    // fe80::1%eth0 or fe80::1%2. A text with a NUL in it is no address, rather
    // than the part before the NUL one.
    // TODO: port should be u16 at the Acton API boundary
    fn parse(text: *Str, port: i64) ?Address {
        const address = cString(text) orelse return null;
        var a: Address = .{ .storage = @splat(0) };
        if (c.uv_ip4_addr(address, @truncate(port), &a.ip4) == 0) return a;
        a.storage = @splat(0);
        return if (parseIp6(address, @truncate(port), &a.ip6)) a else null;
    }

    // uv_ip6_addr takes an address with the name of an interface that does not
    // exist as one without a zone, which this does not
    fn parseIp6(address: [*:0]const u8, port: c_int, ip6: *Ip6) bool {
        const all = std.mem.span(address);
        const percent = std.mem.indexOfScalar(u8, all, '%') orelse
            return c.uv_ip6_addr(address, port, ip6) == 0;
        var buf: [max_ip]u8 = undefined;
        const ip = std.fmt.bufPrintSentinel(&buf, "{s}", .{all[0..percent]}, 0) catch return false;
        const zone = all[percent + 1 ..];
        if (zone.len == 0 or c.uv_ip6_addr(ip.ptr, port, ip6) != 0) return false;
        ip6.scope_id = for (zone) |digit| {
            if (!std.ascii.isDigit(digit)) break if (windows) 0 else sockets.if_nametoindex(zone.ptr);
        } else std.fmt.parseInt(u32, zone, 10) catch 0;
        return ip6.scope_id != 0;
    }

    // What f, a function of libuv or the system that names an end of a socket,
    // gives for handle, or null if it fails
    fn from(comptime f: anytype, handle: anytype) ?Address {
        var a: Address = undefined;
        var len: c_int = @sizeOf(Address);
        return if (f(handle, @ptrCast(&a), &len) == 0) a else null;
    }

    // The IPv4 address as an IPv4-mapped IPv6 address, ::ffff:192.0.2.1
    fn mapped(self: *const Address) Address {
        var a = unspecified(af_inet6, 0);
        a.ip6.port = self.ip4.port;
        a.ip6.addr = @as([10]u8, @splat(0)) ++ [2]u8{ 0xff, 0xff } ++ self.ip4.addr;
        return a;
    }
};

// Why a listener cannot have address, which is not an IPv4 or IPv6 address
fn invalidAddress(address: *Str) *Str {
    return if (cString(address)) |a|
        format("Address is not an IPv4 or IPv6 address: %s", a)
    else
        c.actStrFromCStringCopy("Address contains a NUL byte");
}

fn is_ipv4(address: *Str) callconv(.c) bool {
    var ip4: Ip4 = undefined;
    return c.uv_ip4_addr(cString(address) orelse return false, 0, &ip4) == 0;
}

fn is_ipv6(address: *Str) callconv(.c) bool {
    var ip6: Ip6 = undefined;
    return Address.parseIp6(cString(address) orelse return false, 0, &ip6);
}

// Handles and requests ////////////////////////////////////////////////////////

fn handleData(comptime T: type, handle: anytype) ?*T {
    return @ptrCast(@alignCast(c.uv_handle_get_data(@ptrCast(handle))));
}

fn setHandleData(handle: anytype, data: ?*anyopaque) void {
    c.uv_handle_set_data(@ptrCast(handle), data);
}

// Closes a handle from env.newHandle, unless it is closing already
fn close(handle: anytype) void {
    const h: *Handle = @ptrCast(handle);
    if (c.uv_is_closing(h) == 0) c.io_close(h);
}

// struct io_request_data in rts/io.h, the data of a request from newRequest
const RequestData = extern struct {
    owner: Word,
    handle: ?*anyopaque,
    value: Word,

    pub const c_name = "struct io_request_data";

    fn of(req: anytype) *RequestData {
        return @ptrCast(@alignCast(c.uv_req_get_data(@ptrCast(req)).?));
    }

    // The data of req, which is freed
    fn take(req: anytype) RequestData {
        const data = of(req).*;
        c.io_request_free(req);
        return data;
    }
};

// A request of kind, a T, with room for extra bytes after it, which holds
// owner, handle and value until it is freed, or null if there is no memory
fn newRequest(comptime T: type, kind: ReqType, extra: usize, owner: Word, handle: *anyopaque, value: Word) ?*T {
    return @ptrCast(@alignCast(c.io_request_alloc(c.uv_req_size(kind) + extra, owner, handle, value)));
}

// A T of malloc, or null if there is no memory
fn create(comptime T: type) ?*T {
    return @ptrCast(@alignCast(c.malloc(@sizeOf(T))));
}

// A handle of kind, a T, of malloc, or null if there is no memory. freeHandle
// frees it once it is closed.
fn createHandle(comptime T: type, kind: env.HandleType) ?*T {
    return @ptrCast(c.malloc(c.uv_handle_size(kind)));
}

fn freeHandle(handle: *Handle) callconv(.c) void {
    c.free(handle);
}

// No uv_buf_t holds more bytes than this, IO_MAX_BUF_LEN in rts/io.h
const max_piece = 1 << 30;

fn uvBuf(data: []const u8) UvBuf {
    return .{ .base = @constCast(data.ptr), .len = @intCast(data.len) };
}

fn received(buf: *const UvBuf, nread: isize) *Bytes {
    return c.actBytesFromCStringLengthCopy(@ptrCast(buf.base.?), nread);
}

// Host names //////////////////////////////////////////////////////////////////

// struct addrinfo in netdb.h
const AddrInfo = if (windows or macos) extern struct {
    flags: c_int = 0,
    family: c_int,
    socktype: c_int,
    protocol: c_int,
    addrlen: if (windows) usize else u32 = 0,
    canonname: ?[*:0]u8 = null,
    addr: ?*const Sockaddr = null,
    next: ?*AddrInfo = null,

    pub const c_name = "struct addrinfo";
    pub const c_fields = addrinfo_fields;
} else extern struct {
    flags: c_int = 0,
    family: c_int,
    socktype: c_int,
    protocol: c_int,
    addrlen: u32 = 0,
    addr: ?*const Sockaddr = null,
    canonname: ?[*:0]u8 = null,
    next: ?*AddrInfo = null,

    pub const c_name = "struct addrinfo";
    pub const c_fields = addrinfo_fields;
};

const addrinfo_fields = .{
    .flags = "ai_flags",
    .family = "ai_family",
    .socktype = "ai_socktype",
    .protocol = "ai_protocol",
    .addrlen = "ai_addrlen",
    .canonname = "ai_canonname",
    .addr = "ai_addr",
    .next = "ai_next",
};

// The lookup of a host name for data, whose method resolved gets the result.
//
// The request is in malloc memory, since the queue of libuv's thread pool
// links it to requests of tlsuv, which are too, where the collector does not
// see the links. Only the request refers to the data, so that is in memory of
// GC_malloc_uncollectable, which the collector scans and does not free.
fn Lookup(comptime Data: type) type {
    return struct {
        // Starts the lookup of host. libuv copies host and hints.
        fn start(host: [*:0]const u8, hints: *const AddrInfo, data: Data) c_int {
            const held: *Data = @ptrCast(@alignCast(c.GC_malloc_uncollectable(@sizeOf(Data)) orelse return uv_enomem));
            held.* = data;
            const req: *GetAddrInfo = @ptrCast(c.malloc(c.uv_req_size(.getaddrinfo)) orelse {
                c.GC_free(held);
                return uv_enomem;
            });
            c.uv_req_set_data(@ptrCast(req), held);
            const r = c.uv_getaddrinfo(c.get_uv_loop(), req, done, host, null, hints);
            if (r != 0) {
                c.GC_free(held);
                c.free(req);
            }
            return r;
        }

        fn done(req: *GetAddrInfo, status: c_int, addresses: ?*AddrInfo) callconv(.c) void {
            const held: *Data = @ptrCast(@alignCast(c.uv_req_get_data(@ptrCast(req)).?));
            held.resolved(status, addresses);
            c.uv_freeaddrinfo(addresses);
            c.GC_free(held);
            c.free(req);
        }
    };
}

// A lookup of the addresses of name for the functions of net.act
const NameLookup = struct {
    name: *Str,
    on_resolve: *Action,
    on_error: *Action,

    fn start(self: NameLookup, family: c_int, socktype: c_int, protocol: c_int) void {
        // getaddrinfo takes the name as a C string, which ends at a NUL, so
        // that a name with a NUL in it would look up the part before the NUL
        const host = cString(self.name) orelse {
            _ = self.on_error.call2(self.name, c.actStrFromCStringCopy("Unable to run DNS query: name contains a NUL byte"));
            return;
        };
        const hints: AddrInfo = .{
            // getaddrinfo of macOS takes no flags for AI_DEFAULT, whose
            // AI_V4MAPPED_CFG answers an AAAA lookup of an IPv4 address, or of
            // a name with IPv4 addresses only, with IPv4-mapped addresses
            // (::ffff:127.0.0.1). Linux finds no address. Keep the rest.
            .flags = if (macos) ai_addrconfig else 0,
            .family = family,
            .socktype = socktype,
            .protocol = protocol,
        };
        const r = Lookup(NameLookup).start(host, &hints, self);
        if (r != 0) report(@src(), .warn, self.on_error, self.name, format("Unable to run DNS query: %s", c.uv_strerror(r)));
    }

    fn resolved(self: *NameLookup, status: c_int, addresses: ?*AddrInfo) void {
        if (status != 0) {
            _ = self.on_error.call2(self.name, format("DNS lookup error: %s", c.uv_strerror(status)));
            return;
        }
        const list = List.sized(0);
        var next = addresses;
        while (next) |a| : (next = a.next) {
            // Without the zone, unlike Sockaddr.text
            var ip: [max_ip]c_char = undefined;
            if (c.uv_ip_name(a.addr.?, &ip, ip.len) == 0)
                list.append(c.actStrFromCStringCopy(@ptrCast(&ip)));
        }
        _ = self.on_resolve.call1(list);
    }
};

fn _lookup_a(name: *Str, on_resolve: *Action, on_error: *Action) callconv(.c) ?*NoneType {
    NameLookup.start(.{ .name = name, .on_resolve = on_resolve, .on_error = on_error }, af_inet, sock_stream, ipproto_tcp);
    return null;
}

fn _lookup_aaaa(name: *Str, on_resolve: *Action, on_error: *Action) callconv(.c) ?*NoneType {
    NameLookup.start(.{ .name = name, .on_resolve = on_resolve, .on_error = on_error }, af_inet6, sock_stream, ipproto_tcp);
    return null;
}

fn _lookup_udp_a(name: *Str, on_resolve: *Action, on_error: *Action) callconv(.c) ?*NoneType {
    NameLookup.start(.{ .name = name, .on_resolve = on_resolve, .on_error = on_error }, af_inet, sock_dgram, ipproto_udp);
    return null;
}

fn _lookup_udp_aaaa(name: *Str, on_resolve: *Action, on_error: *Action) callconv(.c) ?*NoneType {
    NameLookup.start(.{ .name = name, .on_resolve = on_resolve, .on_error = on_error }, af_inet6, sock_dgram, ipproto_udp);
    return null;
}

// Dual-stack sockets on a free port ///////////////////////////////////////////

// macOS picks the port of a dual-stack socket that binds port 0 without a look
// at IPv4 sockets. When an IPv4 socket has that port, what goes to an IPv4
// address on the port goes to the IPv4 socket. An IPv4 socket on 0.0.0.0 that
// binds port 0 gets a port that no IPv4 or dual-stack socket has. The
// dual-stack socket binds that port while the IPv4 socket still has it, so that
// no other socket takes the port in between. An IPv6 socket can have the port,
// so on UV_EADDRINUSE the bind tries again with another.
//
// kind is SOCK_DGRAM or SOCK_STREAM, and f(handle, address) binds the socket.
fn bindDualStack(kind: c_int, address: *const Address, handle: anytype, comptime f: fn (@TypeOf(handle), *const Address) c_int) c_int {
    var a = address.*;
    for (0..8) |_| {
        const sock = sockets.socket(af_inet, kind, 0);
        if (sock < 0) return sysError();
        defer _ = sockets.close(sock);
        var ip4: Address = .unspecified(af_inet, 0);
        var len: c_int = @sizeOf(Ip4);
        if (sockets.bind(sock, ip4.any(), len) != 0 or sockets.getsockname(sock, @ptrCast(&ip4), &len) != 0) return sysError();
        a.ip6.port = ip4.ip4.port;
        const r = f(handle, &a);
        if (r != uv_eaddrinuse) return r;
    }
    return uv_eaddrinuse;
}

// Whether address is :: with port 0
fn isAnyWithPort0(address: *const Address) bool {
    return address.any().family() == af_inet6 and address.ip6.port == 0 and std.mem.allEqual(u8, &address.ip6.addr, 0);
}

// UDP /////////////////////////////////////////////////////////////////////////

// What UDPConnection and UDPListener share
fn UdpSocket(comptime Actor: type) type {
    return struct {
        fn onReceive(udp: *Udp, nread: isize, buf: *const UvBuf, from: ?*const Sockaddr, _: c_uint) callconv(.c) void {
            const self = handleData(Actor, udp) orelse return;
            if (nread < 0) return self.failed(@src(), format("UDP receive error: %s", c.uv_strerror(@intCast(nread))));
            // Nothing more to read, rather than an empty datagram
            const address = from orelse return;
            const sender = address.endpoint() orelse
                return self.failed(@src(), format("Failed to format UDP source address: %s", c.uv_strerror(uv_einval)));
            _ = self.on_receive.call4(self, received(buf, nread), sender.address, int.boxed(sender.port));
            self._bytes_in += @intCast(nread);
            self._datagrams_in += 1;
        }

        // What follows the request to send a datagram, and the data follows
        // it. The buffer lies here since the documentation of WSASendTo says
        // both that it must stay valid until the send is complete and that the
        // call copies it.
        const Datagram = extern struct {
            port: i64,
            buf: UvBuf,

            fn of(req: *UdpSend) *Datagram {
                return @ptrCast(@alignCast(@as([*]u8, @ptrCast(req)) + c.uv_req_size(.udp_send)));
            }
        };

        // Sends a copy of data to the address to, or without it to the one
        // that udp is connected to. An error names it by address and port.
        fn send(self: *Actor, udp: *Udp, data: *Bytes, to: ?*const Address, address: *Str, port: i64) void {
            const len: usize = @intCast(data.nbytes);
            if (len > max_piece) return sendFailed(self, address, port, uv_emsgsize);
            const req = newRequest(UdpSend, .udp_send, @sizeOf(Datagram) + len, self, udp, address) orelse
                return sendFailed(self, address, port, uv_enomem);
            const datagram = Datagram.of(req);
            const copy = @as([*]u8, @ptrCast(datagram)) + @sizeOf(Datagram);
            c.actBytesCopyTo(copy, data);
            datagram.* = .{ .port = port, .buf = uvBuf(copy[0..len]) };
            const r = c.uv_udp_send(req, udp, @ptrCast(&datagram.buf), 1, if (to) |a| a.any() else null, onSent);
            if (r != 0) {
                c.io_request_free(req);
                return sendFailed(self, address, port, r);
            }
            self._bytes_out += len;
            self._datagrams_out += 1;
        }

        fn onSent(req: *UdpSend, status: c_int) callconv(.c) void {
            const port = Datagram.of(req).port;
            const data: RequestData = .take(req);
            // UV_ECANCELED: the socket was closed with the datagram queued
            if (status < 0 and status != uv_ecanceled)
                sendFailed(@ptrCast(@alignCast(data.owner.?)), @ptrCast(@alignCast(data.value.?)), port, status);
        }

        fn sendFailed(self: *Actor, address: *Str, port: i64, err: c_int) void {
            // The address has no NUL in it, or it would be none
            sendFailedTo(self, addressPort(cString(address).?, port), c.uv_strerror(err));
        }

        fn sendFailedTo(self: *Actor, destination: [*:0]const u8, reason: [*:0]const u8) void {
            self.failed(@src(), format("Failed to send UDP datagram to %s: %s", destination, reason));
        }

        fn stop(self: *Actor) void {
            const udp = self._sock orelse return;
            self._sock = null;
            _ = c.uv_udp_recv_stop(udp);
            close(udp);
        }
    };
}

// struct netQ_UDPConnection in the generated net.h
const UDPConnection = extern struct {
    actor: common.ActorFields,
    cap: Word,
    address: *Str,
    on_connect: *Action,
    on_receive: *Action,
    on_error: *Action,
    _sock: ?*Udp,
    _dns_error: Word,
    _local_address: *Str,
    _remote_address: *Str,
    port: i64,
    connect_timeout: f64,
    _state: i64,
    _dns_errors: i64,
    _local_port: i64,
    _ip_version: i64,
    STATE_NONE: i64,
    STATE_RESOLVING: i64,
    STATE_CONNECTING: i64,
    STATE_CONNECTED: i64,
    STATE_CLOSED: i64,
    _connections: i64,
    _consecutive_connect_errors: i64,
    _bytes_in: u64,
    _bytes_out: u64,
    _datagrams_in: u64,
    _datagrams_out: u64,

    pub const c_name = "struct netQ_UDPConnection";
    pub const c_fields = .{ .actor = "" };

    const Socket = UdpSocket(UDPConnection);

    fn failed(self: *UDPConnection, src: Src, text: *Str) void {
        report(src, .warn, self.on_error, self, text);
    }

    fn _pin_affinityG_local(_: *UDPConnection, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        return .proceed(cont, null);
    }

    fn _connect4G_local(self: *UDPConnection, cont: ?*Cont, ip_address: *Str) callconv(.c) R {
        self.connect(ip_address, af_inet);
        return .proceed(cont, null);
    }

    fn _connect6G_local(self: *UDPConnection, cont: ?*Cont, ip_address: *Str) callconv(.c) R {
        self.connect(ip_address, af_inet6);
        return .proceed(cont, null);
    }

    fn connect(self: *UDPConnection, ip_address: *Str, comptime family: c_int) void {
        const version = if (family == af_inet) "4" else "6";
        log(@src(), .debug, format("UDP connecting over IPv" ++ version ++ " to %s", cString(ip_address) orelse ""));
        const udp = env.newHandle(Udp, .udp);
        const r = self.start(udp, ip_address, family);
        if (r != 0) {
            const text = format("Error in UDP setup over IPv" ++ version ++ ": %s", c.uv_strerror(r));
            log(@src(), .warn, text);
            _ = c.netQ_UDPConnectionD__udp_failed(self, r, text);
            return;
        }
        wbar.store(&self._sock, udp);
        self._ip_version = if (family == af_inet) 4 else 6;
        setLocal(self, .from(c.uv_udp_getsockname, udp));
        wbar.store(&self._remote_address, ip_address);
        _ = c.netQ_UDPConnectionD__udp_connected(self);
    }

    fn start(self: *UDPConnection, udp: *Udp, ip_address: *Str, family: c_int) c_int {
        var r = c.uv_udp_init(c.get_uv_loop(), udp);
        if (r != 0) return r;
        const local: Address = .unspecified(family, 0);
        r = c.uv_udp_bind(udp, local.any(), 0);
        if (r == 0)
            r = if (Address.parse(ip_address, self.port)) |remote| c.uv_udp_connect(udp, remote.any()) else uv_einval;
        if (r == 0) {
            setHandleData(udp, self);
            r = c.uv_udp_recv_start(udp, c.alloc_buffer, Socket.onReceive);
        }
        if (r != 0) close(udp);
        return r;
    }

    fn writeG_local(self: *UDPConnection, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        if (self._sock) |udp| Socket.send(self, udp, data, null, self._remote_address, self.port);
        return .proceed(cont, null);
    }

    fn closeG_local(self: *UDPConnection, cont: ?*Cont) callconv(.c) R {
        self._state = self.STATE_CLOSED;
        Socket.stop(self);
        return .proceed(cont, null);
    }

    fn __resume__(self: *UDPConnection) callconv(.c) ?*NoneType {
        self._state = self.STATE_CLOSED;
        reportResume(self.on_error, self);
        return null;
    }
};

// struct netQ_UDPListener in the generated net.h
const UDPListener = extern struct {
    actor: common.ActorFields,
    cap: Word,
    address: *Str,
    on_listen: *Action,
    on_receive: *Action,
    on_error: *Action,
    _sock: ?*Udp,
    _local_address: *Str,
    port: i64,
    recv_buffer_size: i64,
    _local_port: i64,
    _bytes_in: u64,
    _bytes_out: u64,
    _datagrams_in: u64,
    _datagrams_out: u64,

    pub const c_name = "struct netQ_UDPListener";
    pub const c_fields = .{ .actor = "" };

    const Socket = UdpSocket(UDPListener);

    fn failed(self: *UDPListener, src: Src, text: *Str) void {
        report(src, .warn, self.on_error, self, text);
    }

    fn _initG_local(self: *UDPListener, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        if (self.start()) |failure|
            report(@src(), .warn, self.on_listen, self, failure)
        else
            _ = self.on_listen.call2(self, null);
        return .proceed(cont, null);
    }

    // Opens the socket, or gives why it could not
    fn start(self: *UDPListener) ?*Str {
        // The address "" is any address, IPv4 too, or on a host without IPv6
        // IPv4 alone
        const any = self.address.nbytes == 0;
        var address: Address = if (any)
            .unspecified(af_inet6, self.port)
        else
            Address.parse(self.address, self.port) orelse return invalidAddress(self.address);

        const udp = env.newHandle(Udp, .udp);
        var r = c.uv_udp_init_ex(c.get_uv_loop(), udp, @intCast(address.any().family()));
        if (any and r == uv_eafnosupport) {
            address = .unspecified(af_inet, self.port);
            r = c.uv_udp_init_ex(c.get_uv_loop(), udp, af_inet);
        }
        if (r != 0) return format("Failed to initialize UDP listener: %s", c.uv_strerror(r));

        const failure = failure: {
            r = bind(udp, &address, any);
            if (r != 0) break :failure "Error in UDP bind: %s";
            if (self.recv_buffer_size != 0) {
                r = setReceiveBuffer(udp, self.recv_buffer_size);
                if (r != 0) break :failure "Failed to set UDP receive buffer size: %s";
            }
            setHandleData(udp, self);
            r = c.uv_udp_recv_start(udp, c.alloc_buffer, Socket.onReceive);
            if (r != 0) break :failure "Failed to start reading from UDP listener: %s";

            wbar.store(&self._sock, udp);
            setLocal(self, .from(c.uv_udp_getsockname, udp));
            return null;
        };
        close(udp);
        return format(failure, c.uv_strerror(r));
    }

    // Binds udp, whose socket is open. With any, an IPv6 socket takes IPv4 too,
    // also where IPV6_V6ONLY is 1 for a new socket.
    fn bind(udp: *Udp, address: *const Address, any: bool) c_int {
        // On Windows, uv_udp_bind does it
        if (!windows and address.any().family() == af_inet6) {
            var fd: OsFd = undefined;
            const r = c.uv_fileno(@ptrCast(udp), &fd);
            if (r != 0) return r;
            var v6only: c_int = 0;
            var len: c_int = @sizeOf(c_int);
            if (any and sockets.setsockopt(fd, ipproto_ipv6, ipv6_v6only, &v6only, len) != 0) return sysError();
            if (macos and isAnyWithPort0(address)) {
                if (sockets.getsockopt(fd, ipproto_ipv6, ipv6_v6only, &v6only, &len) != 0) return sysError();
                if (v6only == 0) return bindDualStack(sock_dgram, address, udp, bindTo);
            }
        }
        return bindTo(udp, address);
    }

    fn bindTo(udp: *Udp, address: *const Address) c_int {
        return c.uv_udp_bind(udp, address.any(), 0);
    }

    fn setReceiveBuffer(udp: *Udp, size: i64) c_int {
        if (size <= 0 or size > std.math.maxInt(c_int)) return uv_einval;
        var value: c_int = @intCast(size);
        return c.uv_recv_buffer_size(@ptrCast(udp), &value);
    }

    fn sendG_local(self: *UDPListener, cont: ?*Cont, data: *Bytes, address: *Str, port: i64) callconv(.c) R {
        if (self._sock) |udp| self.sendTo(udp, data, address, port);
        return .proceed(cont, null);
    }

    fn sendTo(self: *UDPListener, udp: *Udp, data: *Bytes, address: *Str, port: i64) void {
        const text = cString(address) orelse {
            // A C string of the bytes ends at the NUL
            const flat = common.strData(address);
            const start_of_it = common.pointerFree(u8, flat.len + 1);
            @memcpy(start_of_it[0..flat.len], flat);
            start_of_it[flat.len] = 0;
            return Socket.sendFailedTo(self, addressPort(@ptrCast(start_of_it.ptr), port), "address contains a NUL byte");
        };
        if (Address.parse(address, port)) |to| {
            // Linux takes an IPv4 address on an IPv6 socket, macOS does not
            // (EINVAL). Both take it as an IPv4-mapped address.
            const map = to.any().family() == af_inet and
                std.mem.indexOfScalar(u8, common.strData(self.address), ':') != null;
            Socket.send(self, udp, data, &if (map) to.mapped() else to, address, port);
        } else if (std.mem.indexOfAny(u8, std.mem.span(text), ":%") != null) {
            // A malformed IPv6 address or zone is no host name
            Socket.sendFailedTo(self, addressPort(text, port), "invalid address");
        } else {
            self.resolveAndSend(udp, data, address, port);
        }
    }

    // Looks up address, a host name, in the address family of the socket, and
    // then sends the datagram
    fn resolveAndSend(self: *UDPListener, udp: *Udp, data: *Bytes, address: *Str, port: i64) void {
        var local: Address = undefined;
        var len: c_int = @sizeOf(Address);
        const err = c.uv_udp_getsockname(udp, @ptrCast(&local), &len);
        if (err != 0) return Socket.sendFailed(self, address, port, err);
        const family = local.any().family();
        const hints: AddrInfo = .{
            .flags = if (family == af_inet6) ai_v4mapped else 0,
            .family = family,
            .socktype = sock_dgram,
            .protocol = ipproto_udp,
        };
        const waiting: Waiting = .{ .listener = self, .data = data, .address = address, .port = port };
        const r = Lookup(Waiting).start(cString(address).?, &hints, waiting);
        if (r != 0) waiting.unresolved(r);
    }

    // A datagram that waits for the address of its host name
    const Waiting = struct {
        listener: *UDPListener,
        data: *Bytes,
        address: *Str,
        port: i64,

        fn resolved(self: *Waiting, status: c_int, addresses: ?*AddrInfo) void {
            // The listener can be closed by now
            const udp = self.listener._sock orelse return;
            if (status != 0 or addresses == null) return self.unresolved(if (status != 0) status else uv_eai_noname);
            const found = addresses.?.addr.?;
            var to: Address = .{ .storage = @splat(0) };
            if (found.family() == af_inet) to.ip4 = found.ip4().* else to.ip6 = found.ip6().*;
            to.ip4.port = std.mem.nativeToBig(u16, @truncate(@as(u64, @bitCast(self.port))));
            Socket.send(self.listener, udp, self.data, &to, self.address, self.port);
        }

        fn unresolved(self: *const Waiting, err: c_int) void {
            const reason = format("unable to resolve host name: %s", c.uv_strerror(err));
            Socket.sendFailedTo(self.listener, addressPort(cString(self.address).?, self.port), cString(reason).?);
        }
    };

    fn set_recv_buffer_sizeG_local(self: *UDPListener, cont: ?*Cont, size: i64) callconv(.c) R {
        if (self._sock) |udp| {
            const r = setReceiveBuffer(udp, size);
            if (r != 0) self.failed(@src(), format("Failed to set UDP receive buffer size: %s", c.uv_strerror(r)));
        }
        return .proceed(cont, null);
    }

    fn get_recv_buffer_sizeG_local(self: *UDPListener, cont: ?*Cont) callconv(.c) R {
        var value: c_int = 0;
        if (self._sock) |udp| if (c.uv_recv_buffer_size(@ptrCast(udp), &value) != 0) {
            value = 0;
        };
        return .proceed(cont, int.boxed(@as(i64, value)));
    }

    fn closeG_local(self: *UDPListener, cont: ?*Cont) callconv(.c) R {
        Socket.stop(self);
        return .proceed(cont, null);
    }

    fn __resume__(self: *UDPListener) callconv(.c) ?*NoneType {
        reportResume(self.on_listen, self);
        return null;
    }
};

// TCP /////////////////////////////////////////////////////////////////////////

// Binds server and listens on it, on any address when address is "", or gives
// why it could not. protocol, which the text names, is TCP or TLS.
fn listen(server: *Tcp, address: *Str, port: i64, on_connection: *const fn (*Stream, c_int) callconv(.c) void, comptime protocol: []const u8) ?*Str {
    const any = address.nbytes == 0;
    // libuv makes an IPv6 socket dual-stack
    const wanted: Address = if (any)
        .unspecified(af_inet6, port)
    else
        Address.parse(address, port) orelse return invalidAddress(address);
    var r = if (macos and isAnyWithPort0(&wanted)) bindDualStack(sock_stream, &wanted, server, bindTcpNow) else bindTcp(server, &wanted);
    if (any and r == uv_eafnosupport) r = bindTcp(server, &.unspecified(af_inet, port));
    if (r != 0) return format("Error in " ++ protocol ++ " bind: %s", c.uv_strerror(r));
    r = c.uv_listen(@ptrCast(server), 1024, on_connection);
    if (r != 0) return format("Error in " ++ protocol ++ " listen: %s", c.uv_strerror(r));
    return null;
}

fn bindTcp(server: *Tcp, address: *const Address) c_int {
    return c.uv_tcp_bind(server, address.any(), 0);
}

// uv_tcp_bind returns 0 on UV_EADDRINUSE and keeps the error for later calls,
// such as uv_tcp_getsockname
fn bindTcpNow(server: *Tcp, address: *const Address) c_int {
    const r = bindTcp(server, address);
    if (r != 0) return r;
    var name: Address = undefined;
    var len: c_int = @sizeOf(Address);
    return c.uv_tcp_getsockname(server, @ptrCast(&name), &len);
}

// What TCPConnection and TCPListenConnection share. Actor.connection(self) is
// where self has its connection, which is null once it is closed, also after a
// restore from the database.
fn TcpSocket(comptime Actor: type) type {
    return struct {
        // Starts to read from the connection, which on_receive gets
        fn startReading(self: *Actor, stream: *Stream) c_int {
            setHandleData(stream, self);
            return c.uv_read_start(stream, c.alloc_buffer, onRead);
        }

        fn onRead(stream: *Stream, nread: isize, buf: *const UvBuf) callconv(.c) void {
            const self = handleData(Actor, stream) orelse return;
            if (nread > 0) {
                _ = self.on_receive.?.call2(self, received(buf, nread));
                if (@hasField(Actor, "_bytes_in")) self._bytes_in += @intCast(nread);
            } else if (nread < 0) {
                // The end of the stream or an error, such as a reset: the
                // connection is over
                if (!lose(self, stream)) {
                    // Another connection of self took its place
                    setHandleData(stream, null);
                    close(stream);
                }
                if (nread == uv_eof) {
                    if (self.on_remote_close) |f| _ = f.call1(self);
                } else {
                    report(@src(), .debug, self.on_error, self, format("TCP read error: %s", c.uv_strerror(@intCast(nread))));
                }
            }
        }

        // Closes stream if it is the connection of self, and gives whether it
        // was
        fn lose(self: *Actor, stream: *Stream) bool {
            const connection = self.connection();
            if (connection.* != stream) return false;
            connection.* = null;
            if (@hasField(Actor, "_state")) self._state = self.STATE_CLOSED;
            setHandleData(stream, null);
            close(stream);
            return true;
        }

        fn write(self: *Actor, data: *Bytes) void {
            const stream = self.connection().* orelse return;
            const bytes = common.bytesData(data);
            const r = c.io_stream_write(stream, @ptrCast(@constCast(bytes.ptr)), bytes.len, self, onWritten);
            if (r < 0) return writeFailed(self, stream, r);
            if (@hasField(Actor, "_bytes_out")) self._bytes_out += bytes.len;
        }

        fn onWritten(req: *Write, status: c_int) callconv(.c) void {
            const data: RequestData = .take(req);
            // UV_ECANCELED: the connection was closed with the write queued
            if (status < 0 and status != uv_ecanceled)
                writeFailed(@ptrCast(@alignCast(data.owner.?)), @ptrCast(data.handle.?), status);
        }

        // Closes the connection and reports the error, unless the connection
        // was closed already
        fn writeFailed(self: *Actor, stream: *Stream, err: c_int) void {
            const text = format("Failed to write to TCP socket: %s", c.uv_strerror(err));
            report(@src(), .debug, if (lose(self, stream)) self.on_error else null, self, text);
        }

        // Closes the connection once what is queued on it is written, and then
        // calls on_close, if there is one, with self
        fn shutdown(self: *Actor, on_close: ?*Action) void {
            const stream = self.connection().* orelse {
                if (on_close) |f| _ = f.call1(self);
                return;
            };
            self.connection().* = null;
            // No more on_receive or on_error
            _ = c.uv_read_stop(stream);
            setHandleData(stream, null);
            const r = r: {
                const req = newRequest(Shutdown, .shutdown, 0, if (on_close != null) self else null, stream, on_close) orelse break :r uv_enomem;
                const r = c.uv_shutdown(req, stream, onShutdown);
                if (r != 0) c.io_request_free(req);
                break :r r;
            };
            if (r != 0) {
                // Nothing to write on a broken connection, for example one
                // that was reset
                log(@src(), .debug, format("TCP shutdown failed, closing handle: %s", c.uv_strerror(r)));
                close(stream);
                if (on_close) |f| _ = f.call1(self);
            }
        }

        fn onShutdown(req: *Shutdown, status: c_int) callconv(.c) void {
            if (status < 0 and status != uv_ecanceled)
                log(@src(), .warn, format("Error in TCP shutdown: %s", c.uv_strerror(status)));
            const data: RequestData = .take(req);
            close(@as(*Stream, @ptrCast(data.handle.?)));
            const on_close: ?*Action = @ptrCast(@alignCast(data.value));
            if (on_close) |f| _ = f.call1(data.owner);
        }

        // Closes the connection with a reset (RST) rather than an orderly
        // shutdown
        fn abort(self: *Actor) void {
            const stream = self.connection().* orelse return;
            self.connection().* = null;
            setHandleData(stream, null);
            if (c.uv_is_closing(@ptrCast(stream)) == 0) c.io_close_reset(@ptrCast(stream));
        }
    };
}

// struct netQ_TCPConnection in the generated net.h
const TCPConnection = extern struct {
    actor: common.ActorFields,
    cap: Word,
    address: *Str,
    on_connect: *Action,
    on_receive: ?*Action,
    on_error: ?*Action,
    on_remote_close: ?*Action,
    _a_res: Word,
    _aaaa_res: Word,
    _sock: ?*Stream,
    _sock4: ?*Tcp,
    _sock4_error: Word,
    _sock6: ?*Tcp,
    _sock6_error: Word,
    _dns_error: Word,
    _local_address: *Str,
    _remote_address: *Str,
    port: i64,
    connect_timeout: f64,
    _sock4_state: i64,
    _sock6_state: i64,
    _attempt: i64,
    STATE_NONE: i64,
    STATE_RESOLVING: i64,
    STATE_CONNECTING: i64,
    STATE_CONNECTED: i64,
    STATE_CLOSED: i64,
    _state: i64,
    _ip_version: i64,
    _local_port: i64,
    _remote_port: i64,
    _connections: i64,
    _consecutive_connect_errors: i64,
    _bytes_in: u64,
    _bytes_out: u64,

    pub const c_name = "struct netQ_TCPConnection";
    pub const c_fields = .{ .actor = "" };

    const Socket = TcpSocket(TCPConnection);

    fn connection(self: *TCPConnection) *?*Stream {
        return &self._sock;
    }

    fn _pin_affinityG_local(_: *TCPConnection, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        return .proceed(cont, null);
    }

    fn _connect4G_local(self: *TCPConnection, cont: ?*Cont, ip_address: *Str) callconv(.c) R {
        Attempt(4).start(self, ip_address);
        return .proceed(cont, null);
    }

    fn _connect6G_local(self: *TCPConnection, cont: ?*Cont, ip_address: *Str) callconv(.c) R {
        Attempt(6).start(self, ip_address);
        return .proceed(cont, null);
    }

    // An attempt to connect over IPv4 or IPv6. Happy Eyeballs makes both and
    // closes the socket of the one that loses.
    fn Attempt(comptime version: comptime_int) type {
        const ip = if (version == 4) "IPv4" else "IPv6";
        return struct {
            fn start(self: *TCPConnection, ip_address: *Str) void {
                log(@src(), .debug, format("TCP connecting over " ++ ip ++ " to %s", cString(ip_address) orelse ""));
                const socket = if (version == 4) &self._sock4 else &self._sock6;
                socket.* = null;
                const r = r: {
                    const address = Address.parse(ip_address, self.port) orelse break :r uv_einval;
                    const tcp = env.newHandle(Tcp, .tcp);
                    const r = c.uv_tcp_init(c.get_uv_loop(), tcp);
                    if (r != 0) break :r r;
                    wbar.store(socket, tcp);
                    break :r connect(self, tcp, &address);
                };
                if (r != 0) failed(self, socket.*, r);
            }

            fn connect(self: *TCPConnection, tcp: *Tcp, address: *const Address) c_int {
                const req = newRequest(Connect, .connect, 0, self, tcp, null) orelse return uv_enomem;
                const r = c.uv_tcp_connect(req, tcp, address.any(), onConnect);
                if (r != 0) c.io_request_free(req);
                return r;
            }

            fn onConnect(req: *Connect, status: c_int) callconv(.c) void {
                const data: RequestData = .take(req);
                const self: *TCPConnection = @ptrCast(@alignCast(data.owner.?));
                const tcp: *Tcp = @ptrCast(data.handle.?);
                // The attempt was abandoned and its socket closed, by close()
                // or since the other attempt won
                if (status == uv_ecanceled) return;
                if (status != 0) return failed(self, tcp, status);
                _ = if (version == 4)
                    c.netQ_TCPConnectionD__connected4(self, tcp)
                else
                    c.netQ_TCPConnectionD__connected6(self, tcp);
            }

            // Closes tcp, unless there is none, and tells self
            fn failed(self: *TCPConnection, tcp: ?*Tcp, err: c_int) void {
                const text = format("Error in TCP connect over " ++ ip ++ ": %s", c.uv_strerror(err));
                log(@src(), .warn, text);
                if (tcp) |t| close(t);
                _ = c.netQ_TCPConnectionD__tcp_failed(self, version, tcp, err, text);
            }
        };
    }

    // A pending connect completes with UV_ECANCELED
    fn closeAttempts(self: *TCPConnection) void {
        if (self._sock4) |tcp| close(tcp);
        if (self._sock6) |tcp| close(tcp);
        self._sock4 = null;
        self._sock6 = null;
    }

    fn _close_attemptsG_local(self: *TCPConnection, cont: ?*Cont) callconv(.c) R {
        self.closeAttempts();
        return .proceed(cont, null);
    }

    fn _read_startG_local(self: *TCPConnection, cont: ?*Cont) callconv(.c) R {
        const stream = self._sock.?;
        const tcp: *const Tcp = @ptrCast(stream);
        const remote: ?Address = .from(c.uv_tcp_getpeername, tcp);
        setLocal(self, .from(c.uv_tcp_getsockname, tcp));
        setRemote(self, remote);
        self._ip_version = if (remote) |a| (if (a.any().family() == af_inet6) 6 else 4) else 0;
        const r = Socket.startReading(self, stream);
        if (r < 0)
            report(@src(), .warn, self.on_error, self, format("Failed to start reading from TCP client socket: %s", c.uv_strerror(r)));
        return .proceed(cont, null);
    }

    fn writeG_local(self: *TCPConnection, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        Socket.write(self, data);
        return .proceed(cont, null);
    }

    fn _closeG_local(self: *TCPConnection, cont: ?*Cont, on_close: *Action) callconv(.c) R {
        Socket.shutdown(self, on_close);
        return .proceed(cont, null);
    }

    fn _abortG_local(self: *TCPConnection, cont: ?*Cont) callconv(.c) R {
        Socket.abort(self);
        return .proceed(cont, null);
    }

    fn __cleanup__G_local(self: *TCPConnection, cont: ?*Cont) callconv(.c) R {
        // An open connection keeps its actor alive through the loop, so this
        // finds only sockets of attempts, or a connection that no longer does
        self.closeAttempts();
        if (self._sock) |stream| close(stream);
        self._sock = null;
        return .proceed(cont, null);
    }

    fn __resume__(self: *TCPConnection) callconv(.c) ?*NoneType {
        self._state = self.STATE_CLOSED;
        // No attempt to connect is in progress, so that a restored message
        // about one finds nothing to report
        self._sock4_state = self.STATE_NONE;
        self._sock6_state = self.STATE_NONE;
        reportResume(self.on_error, self);
        return null;
    }
};

// struct netQ_TCPListener in the generated net.h
const TCPListener = extern struct {
    actor: common.ActorFields,
    cap: Word,
    address: *Str,
    on_listen: *Action,
    on_accept: *Action,
    _stream: ?*Tcp,
    _local_address: *Str,
    port: i64,
    _local_port: i64,

    pub const c_name = "struct netQ_TCPListener";
    pub const c_fields = .{ .actor = "" };

    fn _initG_local(self: *TCPListener, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        const server = env.newHandle(Tcp, .tcp);
        _ = c.uv_tcp_init(c.get_uv_loop(), server);
        if (listen(server, self.address, self.port, onConnection, "TCP")) |failure| {
            close(server);
            report(@src(), .warn, self.on_listen, self, failure);
        } else {
            setHandleData(server, self);
            wbar.store(&self._stream, server);
            setLocal(self, .from(c.uv_tcp_getsockname, server));
            _ = self.on_listen.call2(self, null);
        }
        return .proceed(cont, null);
    }

    fn onConnection(server: *Stream, status: c_int) callconv(.c) void {
        const self = handleData(TCPListener, server) orelse return;
        if (status != 0)
            return self.acceptFailed(status);
        const client = env.newHandle(Tcp, .tcp);
        const init = c.uv_tcp_init(c.get_uv_loop(), client);
        if (init != 0) return self.acceptFailed(init);
        const r = c.uv_accept(server, @ptrCast(client));
        if (r != 0) {
            close(client);
            return self.acceptFailed(r);
        }
        // The handle is in the loop of this worker thread, so the actor of the
        // connection runs on it too
        _ = c.netQ_TCPListenerD_create_tcp_listen_connection(self, null, client, c.get_wtid());
    }

    fn acceptFailed(self: *TCPListener, code: c_int) void {
        _ = c.netQ_TCPListenerD__accept_failed(self, code, format("Failed to accept TCP connection: %s", c.uv_strerror(code)));
    }

    fn stop(self: *TCPListener) void {
        const server = self._stream orelse return;
        self._stream = null;
        close(server);
    }

    fn closeG_local(self: *TCPListener, cont: ?*Cont) callconv(.c) R {
        self.stop();
        return .proceed(cont, null);
    }

    fn __cleanup__G_local(self: *TCPListener, cont: ?*Cont) callconv(.c) R {
        self.stop();
        return .proceed(cont, null);
    }

    fn __resume__(self: *TCPListener) callconv(.c) ?*NoneType {
        reportResume(self.on_listen, self);
        return null;
    }
};

// struct netQ_TCPListenConnection in the generated net.h, a connection that a
// TCPListener accepted
const TCPListenConnection = extern struct {
    actor: common.ActorFields,
    cap: Word,
    server_client: ?*Tcp,
    client: ?*Stream,
    on_receive: ?*Action,
    on_error: ?*Action,
    on_remote_close: ?*Action,
    _local_address: *Str,
    _remote_address: *Str,
    worker_id: i64,
    _initialized: bool,
    _resume_pending: bool,
    _local_port: i64,
    _remote_port: i64,

    pub const c_name = "struct netQ_TCPListenConnection";
    pub const c_fields = .{ .actor = "" };

    const Socket = TcpSocket(TCPListenConnection);

    fn connection(self: *TCPListenConnection) *?*Stream {
        return &self.client;
    }

    fn _initG_local(self: *TCPListenConnection, cont: ?*Cont) callconv(.c) R {
        // None when a restore from the database came first: the connection
        // stays closed, and the actor is not pinned to a worker of the old
        // process
        if (self.server_client) |tcp| {
            // The handle is in the loop of the listener's worker thread. This
            // can run on another, so it must not use the loop. The later
            // messages of the actor run on the listener's.
            c.set_actor_affinity(@intCast(self.worker_id));
            wbar.store(&self.client, @as(*Stream, @ptrCast(tcp)));
            setLocal(self, .from(c.uv_tcp_getsockname, tcp));
            setRemote(self, .from(c.uv_tcp_getpeername, tcp));
        }
        return .proceed(cont, null);
    }

    fn _read_startG_local(self: *TCPListenConnection, cont: ?*Cont) callconv(.c) R {
        if (self.client) |stream| {
            const r = Socket.startReading(self, stream);
            if (r < 0)
                report(@src(), .warn, self.on_error, self, format("Failed to start reading from TCP socket: %s", c.uv_strerror(r)));
        }
        return .proceed(cont, null);
    }

    fn writeG_local(self: *TCPListenConnection, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        Socket.write(self, data);
        return .proceed(cont, null);
    }

    fn closeG_local(self: *TCPListenConnection, cont: ?*Cont) callconv(.c) R {
        Socket.shutdown(self, null);
        return .proceed(cont, null);
    }

    fn abortG_local(self: *TCPListenConnection, cont: ?*Cont) callconv(.c) R {
        Socket.abort(self);
        return .proceed(cont, null);
    }

    fn __cleanup__G_local(self: *TCPListenConnection, cont: ?*Cont) callconv(.c) R {
        // A connection that reads keeps its actor alive through the loop, so
        // this finds only one that was dropped before cb_install()
        self.on_receive = null;
        self.on_error = null;
        self.on_remote_close = null;
        Socket.shutdown(self, null);
        return .proceed(cont, null);
    }

    fn __resume__(self: *TCPListenConnection) callconv(.c) ?*NoneType {
        resumeAccepted(self);
        return null;
    }
};

// __resume__ of the actor of an accepted connection. When the restore comes
// before cb_install(), that reports "resume".
fn resumeAccepted(self: anytype) void {
    if (self.on_error == null) self._resume_pending = true;
    reportResume(self.on_error, self);
}

// TLS /////////////////////////////////////////////////////////////////////////

// The bits of verify_result in tlsuv/tls_engine.h
const cert_expired = 0x0001;
const cert_revoked = 0x0002;
const cert_name_mismatch = 0x0004;
const cert_not_trusted = 0x0008;
const cert_missing = 0x0040;
const cert_skip_verify = 0x0080;
const cert_other = 0x0100;
const cert_future = 0x0200;
const cert_key_usage = 0x0800;
const cert_bad_key = 0x4000;

// struct tlsuv_certificate_s in tlsuv/tls_engine.h
const Certificate = extern struct {
    free: *const fn (*Certificate) callconv(.c) void,

    pub const c_start = "struct tlsuv_certificate_s";
};

// struct tlsuv_private_key_s in tlsuv/tls_engine.h
const PrivateKey = extern struct {
    free: *const fn (*PrivateKey) callconv(.c) void,

    pub const c_start = "struct tlsuv_private_key_s";
};

const Method = *const anyopaque;

// struct tls_context_s in tlsuv/tls_engine.h. The ones that are not used have
// no names.
const TlsContext = extern struct {
    engines: [2]Method,
    free_ctx: *const fn (*TlsContext) callconv(.c) void,
    set_ca_bundle: Method,
    set_own_cert: *const fn (*TlsContext, ?*PrivateKey, ?*Certificate) callconv(.c) c_int,
    verification: [3]Method,
    load_cert: *const fn (*?*Certificate, [*]const u8, usize) callconv(.c) c_int,
    generation: [2]?Method,
    load_key: *const fn (*?*PrivateKey, [*]const u8, usize) callconv(.c) c_int,
    others: [5]?Method,
    strerror: *const fn (c_long) callconv(.c) [*:0]const u8,
    version: Method,

    pub const c_name = "struct tls_context_s";
    pub const c_fields = .{
        .engines = [_][]const u8{ "new_engine", "new_server_engine" },
        .verification = [_][]const u8{ "allow_partial_chain", "set_cert_verify", "parse_pkcs7_certs" },
        .generation = [_][]const u8{ "generate_key", "generate_pkcs11_key" },
        .others = [_][]const u8{ "load_pkcs11_key", "generate_keychain_key", "load_keychain_key", "remove_keychain_key", "generate_csr_to_pem" },
    };
};

// struct tlsuv_engine_s in tlsuv/tls_engine.h. The ones that are not used have
// no names.
const TlsEngine = extern struct {
    others: [13]Method,
    // The certificate at an index of the chain of the peer, in DER
    get_peer_cert: *const fn (*TlsEngine, c_int, *[*]const u8, *usize) callconv(.c) c_int,
    verify_result: *const fn (*TlsEngine) callconv(.c) c_long,
    peer_alert: *const fn (*TlsEngine) callconv(.c) c_int,
    get_tls_version: *const fn (*TlsEngine) callconv(.c) ?[*:0]const u8,

    pub const c_name = "struct tlsuv_engine_s";
    pub const c_fields = .{ .others = [_][]const u8{
        "set_io",          "set_io_fd", "set_protocols", "set_authmode",
        "handshake_state", "handshake", "get_alpn",      "close",
        "write",           "read",      "strerror",      "reset",
        "free",
    } };
};

// uv_connect_t in uv.h
const Connect = extern struct {
    words: [if (windows) 16 else 12]u64,

    pub const c_type = "uv_connect_t";
};

// uv_poll_t in uv.h
const Poll = extern struct {
    words: [if (windows) 52 else if (macos) 21 else 20]u64,

    pub const c_type = "uv_poll_t";
};

// tlsuv_stream_t in tlsuv/tlsuv.h, which starts as a uv_stream_t does. The
// ones that wrap it, ServerStream and ClientStream, are of malloc and free
// themselves once it is closed.
const TlsStream = extern struct {
    data: ?*anyopaque,
    loop: *Loop,
    type: c_uint,
    close_cb: ?Method,
    handle_queue: [2]usize,
    u: [4]usize,
    next: ?*Handle,
    flags: c_uint,
    write_queue_size: usize,
    alloc_cb: ?Method,
    read_cb: ?Method,
    connector: ?Method,
    connect_req: ?*const anyopaque,
    tls: ?*TlsContext,
    tls_engine: ?*TlsEngine,
    is_server: c_int,
    // 0 for no verification of the peer's certificate, 1 for one whose result
    // is only kept, and 2 for one that the handshake needs
    authmode: c_int,
    alpn_count: c_int,
    alpn_protocols: ?*anyopaque,
    host: ?[*:0]u8,
    conn_req: ?*Connect,
    sock: OsSock,
    watcher: Poll,
    queue: [2]usize,
    queue_len: usize,

    pub const c_name = "struct tlsuv_stream_s";
    pub const c_fields = .{ .next = if (windows) "endgame_next" else "next_closing" };

    fn of(stream: *Stream) *TlsStream {
        return @ptrCast(@alignCast(stream));
    }

    // Closes the stream, unless it is closing already. A pending connect and
    // pending writes complete with UV_ECANCELED before on_close.
    fn close(self: *TlsStream, on_close: *const c.CloseCb) void {
        if (c.uv_is_closing(@ptrCast(&self.watcher)) != 0) return;
        _ = c.tlsuv_stream_read_stop(self);
        _ = c.tlsuv_stream_close(self, on_close);
    }

    // Writes data in pieces of at most max_piece, in order, up to the first
    // that tlsuv does not take. The requests keep data alive.
    fn write(self: *TlsStream, data: *Bytes, on_written: *const c.WriteCb) struct { taken: usize, err: c_int } {
        const all = common.bytesData(data);
        var taken: usize = 0;
        // The engine of tlsuv fails an empty write, and there is nothing to
        // send
        while (taken < all.len) {
            const piece = all[taken..@min(all.len, taken + max_piece)];
            const req = newRequest(Write, .write, 0, null, self, @constCast(all.ptr)) orelse
                return .{ .taken = taken, .err = uv_enomem };
            var buf = uvBuf(piece);
            const r = c.tlsuv_stream_write(req, self, &buf, on_written);
            if (r < 0) {
                c.io_request_free(req);
                return .{ .taken = taken, .err = r };
            }
            taken += piece.len;
        }
        return .{ .taken = taken, .err = 0 };
    }

    // The address that f, getsockname or getpeername, gives for the socket
    fn address(self: *TlsStream, comptime f: anytype) ?Address {
        var fd: OsFd = undefined;
        if (c.uv_fileno(@ptrCast(&self.watcher), &fd) != 0) return null;
        return .from(f, if (windows) @intFromPtr(fd) else fd);
    }

    // The chain of certificates of the peer in DER, its own first
    fn peerCertificates(self: *TlsStream) *List {
        const engine = self.tls_engine.?;
        const list = List.sized(0);
        var der: [*]const u8 = undefined;
        var len: usize = undefined;
        var i: c_int = 0;
        while (engine.get_peer_cert(engine, i, &der, &len) == 0) : (i += 1)
            list.append(c.actBytesFromCStringLengthCopy(@ptrCast(der), @intCast(len)));
        return list;
    }

    // Keeps in actor what its methods endpoints and tls_info tell of the
    // stream, whose handshake is complete
    fn describe(self: *TlsStream, actor: anytype) void {
        const engine = self.tls_engine.?;
        setLocal(actor, self.address(sockets.getsockname));
        setRemote(actor, self.address(sockets.getpeername));
        wbar.store(&actor._peer_certificates, self.peerCertificates());
        actor._verify_result = engine.verify_result(engine);
        wbar.store(&actor._alpn, if (c.tlsuv_stream_get_protocol(self)) |alpn| c.actStrFromCStringCopy(alpn) else null);
        wbar.store(&actor._tls_version, c.actStrFromCStringCopy(engine.get_tls_version(engine) orelse ""));
    }

    const FailureInfo = struct {
        alert: c_int = -1,
        flags: c_long = -1,
    };

    // Why the handshake failed: an alert from the peer, or what is wrong with
    // its certificate, or else the error of the engine. has_cert is whether we
    // presented a certificate.
    fn failure(self: *TlsStream, has_cert: bool, info: ?*FailureInfo) *Str {
        const engine = self.tls_engine orelse return c.actStrFromCStringCopy("unable to set up TLS");
        const is_server = self.is_server != 0;
        const peer: [*:0]const u8 = if (is_server) "client" else "server";

        const alert = engine.peer_alert(engine);
        if (alert >= 0) {
            if (info) |out| out.alert = alert;
            const name = alertName(alert) orelse cString(format("%d", alert)).?;
            return format(switch (alert) {
                116 => "%s requires a client certificate (alert %s)",
                48 => "%s does not trust our certificate (alert %s)",
                42...46 => "%s rejected our certificate (alert %s)",
                40 => if (is_server or has_cert)
                    "%s rejected the handshake (alert %s)"
                else
                    "%s rejected the handshake (alert %s), it may require a client certificate",
                else => "%s sent alert %s",
            }, peer, name);
        }

        const flags = engine.verify_result(engine);
        if (flags > 0 and flags & ~@as(c_long, cert_skip_verify) != 0) {
            if (info) |out| out.flags = flags;
            if (flags & cert_missing != 0) return format("%s did not present a certificate", peer);
            var text = format("%s certificate", peer);
            var separator: [*:0]const u8 = " ";
            for (cert_reasons) |reason| {
                if (flags & reason[0] == 0) continue;
                text = format("%s%s%s", cString(text).?, separator, reason[1]);
                if (reason[0] == cert_name_mismatch) if (self.host) |host| {
                    text = format("%s %s", cString(text).?, host);
                };
                separator = ", ";
            }
            return text;
        }

        if (c.tlsuv_stream_get_error(self)) |text| if (text[0] != 0) return c.actStrFromCStringCopy(text);
        return c.actStrFromCStringCopy(c.uv_strerror(uv_econnaborted));
    }
};

const cert_reasons = [_]struct { c_long, [*:0]const u8 }{
    .{ cert_not_trusted, "is not trusted (unknown CA)" },
    .{ cert_name_mismatch, "does not match the server name" },
    .{ cert_expired, "has expired" },
    .{ cert_future, "is not valid yet" },
    .{ cert_revoked, "is revoked" },
    .{ cert_key_usage, "does not allow this use" },
    .{ cert_bad_key, "uses an unacceptable key or signature algorithm" },
    .{ cert_other, "failed verification" },
};

// The name of a TLS alert in RFC 8446, or null
fn alertName(alert: c_int) ?[*:0]const u8 {
    return switch (alert) {
        10 => "unexpected_message",
        20 => "bad_record_mac",
        22 => "record_overflow",
        40 => "handshake_failure",
        42 => "bad_certificate",
        43 => "unsupported_certificate",
        44 => "certificate_revoked",
        45 => "certificate_expired",
        46 => "certificate_unknown",
        47 => "illegal_parameter",
        48 => "unknown_ca",
        49 => "access_denied",
        50 => "decode_error",
        51 => "decrypt_error",
        70 => "protocol_version",
        71 => "insufficient_security",
        80 => "internal_error",
        86 => "inappropriate_fallback",
        90 => "user_canceled",
        109 => "missing_extension",
        110 => "unsupported_extension",
        112 => "unrecognized_name",
        116 => "certificate_required",
        120 => "no_application_protocol",
        else => null,
    };
}

// ALPN protocol names for a stream of tlsuv, which keeps the pointer to the
// array of C strings. The array is in memory of GC_malloc_uncollectable, which
// keeps the strings alive, as they are on the collector's heap.
const Protocols = struct {
    names: []?[*:0]const u8 = &.{},

    // Takes the names in list, or gives an error of libuv, whose text is from
    // failure
    fn set(self: *Protocols, list: *List) c_int {
        const wanted = list.elements();
        if (wanted.len == 0) return 0;
        // tlsuv takes their number as an int
        if (wanted.len > std.math.maxInt(c_int)) return uv_e2big;
        const names: [*]?[*:0]const u8 = @ptrCast(@alignCast(c.GC_malloc_uncollectable(wanted.len * @sizeOf(usize)) orelse return uv_enomem));
        for (names, wanted) |*name, protocol| {
            name.* = cString(@ptrCast(@alignCast(protocol.?))) orelse {
                c.GC_free(@ptrCast(names));
                return uv_einval;
            };
        }
        self.names = names[0..wanted.len];
        return 0;
    }

    fn failure(err: c_int) *Str {
        return c.actStrFromCStringCopy(switch (err) {
            uv_einval => "ALPN protocol contains a NUL byte",
            uv_e2big => "Too many ALPN protocols",
            else => "Failed to allocate TLS ALPN protocol list",
        });
    }

    fn offer(self: Protocols, stream: *TlsStream) void {
        if (self.names.len > 0) _ = c.tlsuv_stream_set_protocols(stream, @intCast(self.names.len), self.names.ptr);
    }

    fn free(self: Protocols) void {
        if (self.names.len > 0) c.GC_free(@ptrCast(self.names.ptr));
    }
};

// A TLS context with its own certificate and key, which every engine that is
// made from the context refers to. A listener and the connections that it
// accepted share one. A client connection with its own CA or certificate has
// one to itself.
const Owner = struct {
    refs: std.atomic.Value(u32) = .init(1),
    context: *TlsContext,
    key: ?*PrivateKey = null,
    cert: ?*Certificate = null,
    // What a listener sets for the streams that it accepts
    authmode: c_int = 0,
    handshake_timeout_ms: u64 = 0,
    protocols: Protocols = .{},

    const Created = union(enum) { owner: *Owner, failure: *Str };

    // One that trusts the CA certificates in ca_pem, or without it those of
    // the system, and that presents cert_pem with key_pem, if they are given.
    // The files are PEM.
    fn fromPem(ca_pem: ?*Bytes, cert_pem: ?*Bytes, key_pem: ?*Bytes) Created {
        // These can raise, which must come before there is something to free
        const ca = if (ca_pem) |b| common.bytesData(b) else null;
        const cert = if (cert_pem) |b| common.bytesData(b) else null;
        const key = if (key_pem) |b| common.bytesData(b) else null;

        const context = c.default_tls_context(if (ca) |b| @ptrCast(b.ptr) else null, if (ca) |b| b.len else 0) orelse
            return .{ .failure = c.actStrFromCStringCopy("Failed to initialize TLS context") };
        const self = create(Owner) orelse {
            context.free_ctx(context);
            return .{ .failure = c.actStrFromCStringCopy("Failed to allocate TLS context owner") };
        };
        self.* = .{ .context = context };
        if (self.load(ca, cert, key)) |failure| {
            self.release();
            return .{ .failure = failure };
        }
        return .{ .owner = self };
    }

    fn load(self: *Owner, ca: ?[]const u8, cert: ?[]const u8, key: ?[]const u8) ?*Str {
        const context = self.context;
        if (ca) |pem| {
            // Every connection parses the CA certificates again. Check them
            // once here, rather than fail every handshake.
            var parsed: ?*Certificate = null;
            const r = context.load_cert(&parsed, pem.ptr, pem.len);
            if (parsed) |p| p.free(p);
            if (r < 0) return format("Failed to load TLS CA certificates: %s", context.strerror(r));
        }
        if (cert == null and key == null) return null;
        if (cert == null or key == null)
            return c.actStrFromCStringCopy("A TLS certificate needs both cert_pem and key_pem");
        var r = context.load_key(&self.key, key.?.ptr, key.?.len);
        if (r != 0) return format("Failed to load TLS key: %s", context.strerror(r));
        r = context.load_cert(&self.cert, cert.?.ptr, cert.?.len);
        if (r != 0) return format("Failed to load TLS cert: %s", context.strerror(r));
        if (context.set_own_cert(context, self.key, self.cert) != 0)
            return c.actStrFromCStringCopy("Failed to set TLS certificate, does it match the key?");
        return null;
    }

    fn retain(self: *Owner) void {
        _ = self.refs.fetchAdd(1, .monotonic);
    }

    fn release(self: *Owner) void {
        if (self.refs.fetchSub(1, .acq_rel) != 1) return;
        _ = self.context.set_own_cert(self.context, null, null);
        if (self.cert) |cert| cert.free(cert);
        if (self.key) |key| key.free(key);
        self.context.free_ctx(self.context);
        self.protocols.free();
        c.free(self);
    }
};

// struct netQ_TLSListener in the generated net.h
const TLSListener = extern struct {
    actor: common.ActorFields,
    cap: Word,
    address: *Str,
    cert_pem: ?*Bytes,
    key_pem: ?*Bytes,
    // null once the listener is closed
    on_listen: ?*Action,
    on_accept: ?*Action,
    ca_pem: ?*Bytes,
    verify_peer: Word,
    protocols: *List,
    _stream: ?*Tcp,
    _tls_owner: ?*Owner,
    _local_address: *Str,
    port: i64,
    client_auth: bool,
    verify_tls: bool,
    handshake_timeout: f64,
    _local_port: i64,

    pub const c_name = "struct netQ_TLSListener";
    pub const c_fields = .{ .actor = "" };

    // The data of the listening handle, both of malloc
    const Server = struct {
        actor: *TLSListener,
        // The streams of ServerStream whose handshake is in progress
        handshakes: std.DoublyLinkedList = .{},

        fn onClose(handle: *Handle) callconv(.c) void {
            c.free(handleData(Server, handle));
            c.free(handle);
        }
    };

    fn _initG_local(self: *TLSListener, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        if (self.start()) |failure|
            report(@src(), .warn, self.on_listen, self, failure)
        else if (self.on_listen) |f|
            _ = f.call2(self, null);
        return .proceed(cont, null);
    }

    // Opens the socket, or gives why it could not
    fn start(self: *TLSListener) ?*Str {
        const owner = switch (Owner.fromPem(self.ca_pem, self.cert_pem, self.key_pem)) {
            .owner => |owner| owner,
            .failure => |failure| return failure,
        };
        const failure = failure: {
            // Without verify_tls, verify_peer decides alone, but still gets
            // the result of the verification
            owner.authmode = if (!self.client_auth) 0 else if (self.verify_tls) 2 else 1;
            if (self.handshake_timeout > 0)
                owner.handshake_timeout_ms = @max(1, std.math.lossyCast(u64, self.handshake_timeout * 1000));
            var r = owner.protocols.set(self.protocols);
            if (r != 0) break :failure Protocols.failure(r);

            const tcp = createHandle(Tcp, .tcp) orelse
                break :failure c.actStrFromCStringCopy("Failed to allocate TLS listener server handle");
            const server = create(Server) orelse {
                c.free(tcp);
                break :failure c.actStrFromCStringCopy("Failed to allocate TLS listener server state");
            };
            r = c.uv_tcp_init(c.get_uv_loop(), tcp);
            if (r != 0) {
                c.free(server);
                c.free(tcp);
                break :failure format("Failed to initialize TLS listener server handle: %s", c.uv_strerror(r));
            }
            server.* = .{ .actor = self };
            setHandleData(tcp, server);
            if (listen(tcp, self.address, self.port, onConnection, "TLS")) |failure| {
                c.uv_close(@ptrCast(tcp), Server.onClose);
                break :failure failure;
            }
            self._stream = tcp;
            self._tls_owner = owner;
            setLocal(self, .from(c.uv_tcp_getsockname, tcp));
            return null;
        };
        owner.release();
        return failure;
    }

    fn onConnection(listening: *Stream, status: c_int) callconv(.c) void {
        const server = handleData(Server, listening).?;
        var peer: ?Address = null;
        const code = if (status == 0) accept(listening, server, &peer) else status;
        if (code != 0) {
            const end: Endpoint = .of(peer);
            const reason = format("Failed to accept TLS connection: %s", c.uv_strerror(code));
            _ = c.netQ_TLSListenerD__accept_failed(server.actor, code, reason, end.address, end.port);
        }
    }

    // tlsuv takes a socket and no handle of libuv, so duplicate the socket.
    fn accept(listening: *Stream, server: *Server, peer: *?Address) c_int {
        const tcp = createHandle(Tcp, .tcp) orelse return uv_enomem;
        var r = c.uv_tcp_init(c.get_uv_loop(), tcp);
        if (r != 0) {
            c.free(tcp);
            return r;
        }
        defer c.uv_close(@ptrCast(tcp), freeHandle);
        r = c.uv_accept(listening, @ptrCast(tcp));
        if (r != 0) return r;
        peer.* = .from(c.uv_tcp_getpeername, tcp);
        var sock: OsSock = undefined;
        r = duplicate(tcp, &sock);
        if (r != 0) return r;
        r = ServerStream.open(server, sock, peer.*);
        if (r != 0) {
            // tlsuv takes the socket only when it could start
            _ = if (windows) sockets.closesocket(sock) else sockets.close(sock);
            server.actor.handshakeFailed(.of(peer.*), format("Failed to start TLS handshake: %s", c.uv_strerror(r)), false, .{});
        }
        return 0;
    }

    fn duplicate(tcp: *Tcp, sock: *OsSock) c_int {
        var fd: OsFd = undefined;
        const r = c.uv_fileno(@ptrCast(tcp), &fd);
        if (r != 0) return r;
        if (windows) {
            var info: sockets.ProtocolInfo = undefined;
            const from = sockets.from_protocol_info;
            sock.* = sockets.invalid_socket;
            if (sockets.WSADuplicateSocketA(@intFromPtr(fd), sockets.GetCurrentProcessId(), &info) == 0)
                sock.* = sockets.WSASocketA(from, from, from, &info, 0, sockets.wsa_flag_overlapped);
            if (sock.* == sockets.invalid_socket) return c.uv_translate_sys_error(sockets.WSAGetLastError());
        } else {
            sock.* = sockets.dup(fd);
            if (sock.* < 0) return sysError();
        }
        return 0;
    }

    fn handshakeFailed(self: *TLSListener, end: Endpoint, reason: *Str, timed_out: bool, info: TlsStream.FailureInfo) void {
        log(@src(), .debug, reason);
        _ = c.netQ_TLSListenerD__handshake_failed(self, reason, end.address, end.port, timed_out, info.alert, info.flags);
    }

    fn stop(self: *TLSListener) void {
        self.on_listen = null;
        self.on_accept = null;
        const tcp = self._stream orelse return;
        self._stream = null;
        const server = handleData(Server, tcp).?;
        while (server.handshakes.popFirst()) |node| {
            const stream: *ServerStream = @fieldParentPtr("node", node);
            stream.server = null;
            stream.close();
        }
        c.uv_close(@ptrCast(tcp), Server.onClose);
        self._tls_owner.?.release();
        self._tls_owner = null;
    }

    fn closeG_local(self: *TLSListener, cont: ?*Cont) callconv(.c) R {
        self.stop();
        return .proceed(cont, null);
    }

    fn __cleanup__G_local(self: *TLSListener, cont: ?*Cont) callconv(.c) R {
        self.stop();
        return .proceed(cont, null);
    }

    fn __resume__(self: *TLSListener) callconv(.c) ?*NoneType {
        reportResume(self.on_listen, self);
        return null;
    }
};

// A stream that a TLSListener accepted. It is in malloc memory until onClose.
const ServerStream = struct {
    tls: TlsStream,
    connect: Connect,
    owner: *Owner,
    // The other end, for messages
    peer: ?Address,
    // Of the listener, during the handshake. null after it and once the
    // listener is closed.
    server: ?*TLSListener.Server,
    node: std.DoublyLinkedList.Node = .{},
    timer: ?*Timer = null,
    timed_out: bool = false,
    // Of the connection, after the handshake. null once the stream is closing.
    actor: ?*TLSListenConnection = null,

    // Starts the handshake on sock
    fn open(server: *TLSListener.Server, sock: OsSock, peer: ?Address) c_int {
        const owner = server.actor._tls_owner.?;
        const self = create(ServerStream) orelse return uv_enomem;
        self.* = .{ .tls = undefined, .connect = std.mem.zeroes(Connect), .owner = owner, .peer = peer, .server = server };
        var r = c.tlsuv_stream_init(c.get_uv_loop(), &self.tls, owner.context);
        if (r != 0) {
            c.free(self);
            return r;
        }
        owner.retain();
        c.tlsuv_stream_set_server(&self.tls, 1);
        self.tls.authmode = owner.authmode;
        owner.protocols.offer(&self.tls);
        server.handshakes.prepend(&self.node);
        // Before the handshake starts, which can complete at once
        if (owner.handshake_timeout_ms > 0) self.startTimer(owner.handshake_timeout_ms);
        r = c.tlsuv_stream_open(&self.connect, &self.tls, sock, onConnect);
        if (r != 0) {
            _ = self.endHandshake();
            self.close();
        }
        return r;
    }

    fn startTimer(self: *ServerStream, timeout_ms: u64) void {
        const timer = createHandle(Timer, .timer) orelse
            return log(@src(), .warn, c.actStrFromCStringCopy("Failed to allocate TLS handshake timer"));
        _ = c.uv_timer_init(c.get_uv_loop(), timer);
        setHandleData(timer, self);
        _ = c.uv_timer_start(timer, onTimeout, timeout_ms, 0);
        self.timer = timer;
    }

    // Closing the stream completes the handshake with UV_ECANCELED
    fn onTimeout(timer: *Timer) callconv(.c) void {
        const self = handleData(ServerStream, timer).?;
        self.timed_out = true;
        self.close();
    }

    // Gives the server of the listener, or null if the listener is closed
    fn endHandshake(self: *ServerStream) ?*TLSListener.Server {
        if (self.timer) |timer| c.uv_close(@ptrCast(timer), freeHandle);
        self.timer = null;
        const server = self.server orelse return null;
        server.handshakes.remove(&self.node);
        self.server = null;
        return server;
    }

    fn onConnect(req: *Connect, status: c_int) callconv(.c) void {
        const self: *ServerStream = @fieldParentPtr("connect", req);
        const server = self.endHandshake() orelse return self.close();
        const listener = server.actor;
        if (status != 0) {
            const end: Endpoint = .of(self.peer);
            const peer = if (self.peer != null) addressPort(cString(end.address).?, end.port) else "?";
            var info: TlsStream.FailureInfo = .{};
            const reason = if (self.timed_out)
                format("TLS handshake with client %s timed out", peer)
            else
                format("TLS handshake with client %s failed: %s", peer, if (status == uv_econnaborted)
                    cString(self.tls.failure(true, &info)).?
                else
                    c.uv_strerror(status));
            listener.handshakeFailed(end, reason, self.timed_out, info);
            return self.close();
        }
        // For the actor of the connection, which releases it
        self.owner.retain();
        _ = c.netQ_TLSListenerD_create_tls_listen_connection(listener, null, self, self.owner, c.get_wtid());
    }

    fn startReading(self: *ServerStream) c_int {
        return c.tlsuv_stream_read_start(&self.tls, c.alloc_buffer, onRead);
    }

    fn onRead(stream: *Stream, nread: isize, buf: *const UvBuf) callconv(.c) void {
        const self: *ServerStream = @alignCast(@fieldParentPtr("tls", TlsStream.of(stream)));
        const actor = self.actor orelse return;
        if (nread > 0) {
            if (actor.on_receive) |f| _ = f.call2(actor, received(buf, nread));
        } else if (nread == uv_eof) {
            self.close();
            if (actor.on_remote_close) |f| _ = f.call1(actor);
        } else if (nread < 0) {
            self.close();
            report(@src(), .debug, actor.on_error, actor, format("TLS listen read error: %s", c.uv_strerror(@intCast(nread))));
        }
    }

    fn onWritten(req: *Write, status: c_int) callconv(.c) void {
        const data: RequestData = .take(req);
        // UV_ECANCELED: the stream was closed with the write queued
        if (status >= 0 or status == uv_ecanceled) return;
        const self: *ServerStream = @alignCast(@fieldParentPtr("tls", @as(*TlsStream, @ptrCast(@alignCast(data.handle.?)))));
        const actor = self.actor orelse return;
        self.close();
        report(@src(), .warn, actor.on_error, actor, writeError(status));
    }

    fn writeError(err: c_int) *Str {
        return format("Failed to write to TLS listen socket: %s", c.uv_strerror(err));
    }

    // Closes the stream, and separates it from its actor
    fn close(self: *ServerStream) void {
        if (self.actor) |actor| {
            actor._stream = null;
            actor.server_stream = null;
            self.actor = null;
        }
        self.tls.close(onClose);
    }

    fn onClose(handle: *Handle) callconv(.c) void {
        const self: *ServerStream = @alignCast(@fieldParentPtr("tls", TlsStream.of(@ptrCast(handle))));
        self.owner.release();
        c.free(self);
    }
};

// struct netQ_TLSListenConnection in the generated net.h, a connection that a
// TLSListener accepted
const TLSListenConnection = extern struct {
    actor: common.ActorFields,
    cap: Word,
    server_stream: ?*ServerStream,
    tls_owner: ?*Owner,
    _stream: ?*ServerStream,
    on_receive: ?*Action,
    on_error: ?*Action,
    on_remote_close: ?*Action,
    _local_address: *Str,
    _remote_address: *Str,
    _peer_certificates: *List,
    _alpn: ?*Str,
    _tls_version: *Str,
    worker_id: i64,
    _initialized: bool,
    _resume_pending: bool,
    _local_port: i64,
    _remote_port: i64,
    _verify_result: i64,

    pub const c_name = "struct netQ_TLSListenConnection";
    pub const c_fields = .{ .actor = "" };

    fn _initG_local(self: *TLSListenConnection, cont: ?*Cont) callconv(.c) R {
        // None when a restore from the database came first, see
        // TCPListenConnection
        if (self.server_stream) |stream| {
            c.set_actor_affinity(@intCast(self.worker_id));
            stream.actor = self;
            self._stream = stream;
            stream.tls.describe(self);
        }
        return .proceed(cont, null);
    }

    fn _read_startG_local(self: *TLSListenConnection, cont: ?*Cont) callconv(.c) R {
        if (self._stream) |stream| {
            const r = stream.startReading();
            if (r < 0)
                report(@src(), .warn, self.on_error, self, format("Failed to start reading from TLS listen socket: %s", c.uv_strerror(r)));
        }
        return .proceed(cont, null);
    }

    fn writeG_local(self: *TLSListenConnection, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        if (self._stream) |stream| {
            const written = stream.tls.write(data, ServerStream.onWritten);
            if (written.err != 0) report(@src(), .warn, self.on_error, self, ServerStream.writeError(written.err));
        }
        return .proceed(cont, null);
    }

    fn stop(self: *TLSListenConnection) void {
        if (self._stream) |stream| stream.close();
        if (self.tls_owner) |owner| owner.release();
        self.tls_owner = null;
    }

    fn closeG_local(self: *TLSListenConnection, cont: ?*Cont) callconv(.c) R {
        self.stop();
        return .proceed(cont, null);
    }

    fn __cleanup__G_local(self: *TLSListenConnection, cont: ?*Cont) callconv(.c) R {
        self.on_receive = null;
        self.on_error = null;
        self.on_remote_close = null;
        self.stop();
        return .proceed(cont, null);
    }

    fn __resume__(self: *TLSListenConnection) callconv(.c) ?*NoneType {
        resumeAccepted(self);
        return null;
    }
};

// The stream of a TLSConnection. It is in malloc memory until onClose.
const ClientStream = struct {
    tls: TlsStream,
    connect: Connect,
    // null once the stream is closing
    actor: ?*TLSConnection,
    // The one of the actor that this stream is for
    attempt: i64,
    connected: bool = false,
    has_cert: bool,
    // null for the default context of tlsuv
    owner: ?*Owner,
    protocols: Protocols = .{},

    fn onConnect(req: *Connect, status: c_int) callconv(.c) void {
        const self: *ClientStream = @fieldParentPtr("connect", req);
        const actor = self.actor orelse return self.close();
        // UV_ECONNABORTED: the handshake failed, on a TCP connection
        if (status == uv_econnaborted)
            return self.fail(@src(), status, format("TLS handshake failed: %s", cString(self.tls.failure(self.has_cert, null)).?));
        if (status != 0)
            return self.fail(@src(), status, format("Error in TLS TCP connect: %s", c.uv_strerror(status)));
        // With verify_peer, reading starts once that accepts the server, so
        // that nothing is received from one that it rejects
        const r = if (actor.verify_peer == null) self.startReading() else 0;
        if (r < 0) return self.fail(@src(), r, readError(r));
        self.connected = true;
        self.tls.describe(actor);
        if (actor.on_connect != null)
            _ = c.netQ_TLSConnectionD__tls_connected(actor, self.attempt)
        else
            self.close();
    }

    fn startReading(self: *ClientStream) c_int {
        return c.tlsuv_stream_read_start(&self.tls, c.alloc_buffer, onRead);
    }

    fn readError(err: c_int) *Str {
        return format("Failed to start reading from TLS TCP socket: %s", c.uv_strerror(err));
    }

    fn onRead(stream: *Stream, nread: isize, buf: *const UvBuf) callconv(.c) void {
        const self: *ClientStream = @alignCast(@fieldParentPtr("tls", TlsStream.of(stream)));
        const actor = self.actor orelse return;
        if (nread > 0) {
            if (actor.on_receive) |f| {
                _ = f.call2(actor, received(buf, nread));
                actor._bytes_in += @intCast(nread);
            }
        } else if (nread == uv_eof) {
            self.close();
            if (actor.on_remote_close) |f| _ = f.call1(actor);
        } else if (nread < 0) {
            const err: c_int = @intCast(nread);
            // UV_ECONNABORTED: an error of TLS rather than of the socket
            const reason = if (err == uv_econnaborted) cString(self.tls.failure(self.has_cert, null)).? else c.uv_strerror(err);
            self.fail(@src(), err, format("TLS read error: %s", reason));
        }
    }

    fn onWritten(req: *Write, status: c_int) callconv(.c) void {
        const data: RequestData = .take(req);
        // UV_ECANCELED: the stream was closed with the write queued
        if (status >= 0 or status == uv_ecanceled) return;
        const self: *ClientStream = @alignCast(@fieldParentPtr("tls", @as(*TlsStream, @ptrCast(@alignCast(data.handle.?)))));
        self.fail(@src(), status, writeError(status));
    }

    fn writeError(err: c_int) *Str {
        return format("Failed to write to TLS TCP socket: %s", c.uv_strerror(err));
    }

    // Closes the stream, and tells the actor why, unless they are separated
    // already
    fn fail(self: *ClientStream, src: Src, err: c_int, text: *Str) void {
        log(src, .debug, text);
        const actor = self.actor orelse return;
        self.close();
        actor.failed(self.attempt, err, text);
    }

    // Closes the stream, and separates it from its actor
    fn close(self: *ClientStream) void {
        if (self.actor) |actor| {
            actor._stream = null;
            self.actor = null;
        }
        self.tls.close(onClose);
    }

    fn onClose(handle: *Handle) callconv(.c) void {
        const self: *ClientStream = @alignCast(@fieldParentPtr("tls", TlsStream.of(@ptrCast(handle))));
        self.free();
    }

    fn free(self: *ClientStream) void {
        self.protocols.free();
        if (self.owner) |owner| owner.release();
        c.free(self);
    }
};

// struct netQ_TLSConnection in the generated net.h
const TLSConnection = extern struct {
    actor: common.ActorFields,
    cap: Word,
    address: *Str,
    on_connect: ?*Action,
    on_receive: ?*Action,
    on_error: ?*Action,
    on_remote_close: ?*Action,
    protocols: *List,
    ca_pem: ?*Bytes,
    cert_pem: ?*Bytes,
    key_pem: ?*Bytes,
    server_name: ?*Str,
    verify_peer: Word,
    _stream: ?*ClientStream,
    _local_address: *Str,
    _remote_address: *Str,
    _peer_certificates: *List,
    _alpn: ?*Str,
    _tls_version: *Str,
    port: i64,
    verify_tls: bool,
    connect_timeout: f64,
    STATE_NONE: i64,
    STATE_CONNECTING: i64,
    STATE_CONNECTED: i64,
    STATE_CLOSED: i64,
    _state: i64,
    _attempt: i64,
    _local_port: i64,
    _remote_port: i64,
    _verify_result: i64,
    _connections: i64,
    _consecutive_connect_errors: i64,
    _bytes_in: u64,
    _bytes_out: u64,

    pub const c_name = "struct netQ_TLSConnection";
    pub const c_fields = .{ .actor = "" };

    fn _pin_affinityG_local(_: *TLSConnection, cont: ?*Cont) callconv(.c) R {
        c.pin_actor_affinity();
        return .proceed(cont, null);
    }

    fn _connect_tlsG_local(self: *TLSConnection, cont: ?*Cont) callconv(.c) R {
        if (self.start()) |failure| {
            log(@src(), .warn, failure.text);
            self.failed(self._attempt, failure.err, failure.text);
        }
        return .proceed(cont, null);
    }

    const Failure = struct {
        err: c_int,
        text: *Str,

        fn init(err: c_int, text: [*:0]const u8) Failure {
            return .{ .err = err, .text = c.actStrFromCStringCopy(text) };
        }
    };

    // Starts to connect, or gives why it could not
    fn start(self: *TLSConnection) ?Failure {
        // tlsuv takes the address and the server name as C strings, which end
        // at a NUL
        const address = cString(self.address) orelse return .init(uv_einval, "Address contains a NUL byte");
        const server_name = if (self.server_name) |name|
            cString(name) orelse return .init(uv_einval, "Server name contains a NUL byte")
        else
            null;
        // A context of our own for a private CA or a client certificate, else
        // the default one of tlsuv
        const owner = if (self.ca_pem == null and self.cert_pem == null and self.key_pem == null) null else switch (Owner.fromPem(self.ca_pem, self.cert_pem, self.key_pem)) {
            .owner => |owner| owner,
            .failure => |text| return .{ .err = uv_einval, .text = text },
        };

        const stream = create(ClientStream) orelse {
            if (owner) |o| o.release();
            return .init(uv_enomem, "Failed to allocate TLS stream");
        };
        stream.* = .{
            .tls = undefined,
            .connect = std.mem.zeroes(Connect),
            .actor = self,
            .attempt = self._attempt,
            .has_cert = self.cert_pem != null,
            .owner = owner,
        };
        var r = stream.protocols.set(self.protocols);
        if (r != 0) {
            stream.free();
            return .{ .err = r, .text = Protocols.failure(r) };
        }
        r = c.tlsuv_stream_init(c.get_uv_loop(), &stream.tls, if (owner) |o| o.context else null);
        if (r != 0) {
            stream.free();
            return .{ .err = r, .text = format("Failed to initialize TLS stream: %s", c.uv_strerror(r)) };
        }
        // Without verify_tls, verify_peer decides alone, but still gets the
        // result of the verification
        if (!self.verify_tls) stream.tls.authmode = if (self.verify_peer != null) 1 else 0;
        stream.protocols.offer(&stream.tls);

        // Before the connect, which can call back at once, to a close that
        // clears it
        self._stream = stream;
        r = c.tlsuv_stream_connect(&stream.connect, &stream.tls, address, @truncate(self.port), ClientStream.onConnect);
        if (r != 0) {
            stream.close();
            return .{ .err = r, .text = format("Failed to start TLS TCP connect: %s", c.uv_strerror(r)) };
        }
        // tlsuv_stream_connect makes the address the name for SNI and for the
        // verification of the certificate. The engine takes the name only once
        // TCP is connected, so it can be replaced here.
        if (server_name) |name| _ = c.tlsuv_stream_set_hostname(&stream.tls, if (name[0] != 0) name else null);
        return null;
    }

    fn failed(self: *TLSConnection, attempt: i64, err: c_int, text: *Str) void {
        // null once __cleanup__ has run
        if (self.on_error != null) _ = c.netQ_TLSConnectionD__tls_failed(self, attempt, -1, err, text);
    }

    // Gives None, or why it could not
    fn _start_readingG_local(self: *TLSConnection, cont: ?*Cont) callconv(.c) R {
        const stream = self._stream orelse return .proceed(cont, c.actStrFromCStringCopy("TLS connection closed"));
        const r = stream.startReading();
        if (r >= 0) return .proceed(cont, null);
        const text = ClientStream.readError(r);
        log(@src(), .debug, text);
        stream.close();
        return .proceed(cont, text);
    }

    // Gives whether TCP was connected
    fn _abandon_handshakeG_local(self: *TLSConnection, cont: ?*Cont) callconv(.c) R {
        var handshaking = false;
        if (self._stream) |stream| {
            // tlsuv makes the engine once TCP is connected
            handshaking = stream.tls.tls_engine != null;
            stream.close();
        }
        return .proceed(cont, Bool.box(handshaking));
    }

    fn writeG_local(self: *TLSConnection, cont: ?*Cont, data: *Bytes) callconv(.c) R {
        if (self._stream) |stream| {
            // There is no engine to write to before the handshake is complete
            if (stream.connected) {
                const written = stream.tls.write(data, ClientStream.onWritten);
                self._bytes_out += written.taken;
                if (written.err != 0) report(@src(), .debug, self.on_error, self, ClientStream.writeError(written.err));
            } else if (self.on_error) |f| {
                _ = f.call2(self, c.actStrFromCStringCopy("TLS connection not established"));
            }
        }
        return .proceed(cont, null);
    }

    fn _closeG_local(self: *TLSConnection, cont: ?*Cont, on_close: *Action) callconv(.c) R {
        if (self._stream) |stream| stream.close();
        _ = on_close.call1(self);
        return .proceed(cont, null);
    }

    fn __cleanup__G_local(self: *TLSConnection, cont: ?*Cont) callconv(.c) R {
        self.on_connect = null;
        self.on_receive = null;
        self.on_error = null;
        self.on_remote_close = null;
        if (self._stream) |stream| stream.close();
        return .proceed(cont, null);
    }

    fn __resume__(self: *TLSConnection) callconv(.c) ?*NoneType {
        self._state = self.STATE_CLOSED;
        reportResume(self.on_error, self);
        return null;
    }
};

////////////////////////////////////////////////////////////////////////////////

fn extInit() callconv(.c) void {}

pub const c_exports = .{
    .{ "netQ___ext_init__", &extInit },
    .{ "netQ_is_ipv4", &is_ipv4 },
    .{ "netQ_is_ipv6", &is_ipv6 },
    .{ "netQ__lookup_a", &_lookup_a },
    .{ "netQ__lookup_aaaa", &_lookup_aaaa },
    .{ "netQ__lookup_udp_a", &_lookup_udp_a },
    .{ "netQ__lookup_udp_aaaa", &_lookup_udp_aaaa },
    .{ "netQ_UDPConnectionD__pin_affinityG_local", &UDPConnection._pin_affinityG_local },
    .{ "netQ_UDPConnectionD__connect4G_local", &UDPConnection._connect4G_local },
    .{ "netQ_UDPConnectionD__connect6G_local", &UDPConnection._connect6G_local },
    .{ "netQ_UDPConnectionD_writeG_local", &UDPConnection.writeG_local },
    .{ "netQ_UDPConnectionD_closeG_local", &UDPConnection.closeG_local },
    .{ "netQ_UDPConnectionD___resume__", &UDPConnection.__resume__ },
    .{ "netQ_UDPListenerD__initG_local", &UDPListener._initG_local },
    .{ "netQ_UDPListenerD_sendG_local", &UDPListener.sendG_local },
    .{ "netQ_UDPListenerD_set_recv_buffer_sizeG_local", &UDPListener.set_recv_buffer_sizeG_local },
    .{ "netQ_UDPListenerD_get_recv_buffer_sizeG_local", &UDPListener.get_recv_buffer_sizeG_local },
    .{ "netQ_UDPListenerD_closeG_local", &UDPListener.closeG_local },
    .{ "netQ_UDPListenerD___resume__", &UDPListener.__resume__ },
    .{ "netQ_TCPConnectionD__pin_affinityG_local", &TCPConnection._pin_affinityG_local },
    .{ "netQ_TCPConnectionD__connect4G_local", &TCPConnection._connect4G_local },
    .{ "netQ_TCPConnectionD__connect6G_local", &TCPConnection._connect6G_local },
    .{ "netQ_TCPConnectionD__close_attemptsG_local", &TCPConnection._close_attemptsG_local },
    .{ "netQ_TCPConnectionD__read_startG_local", &TCPConnection._read_startG_local },
    .{ "netQ_TCPConnectionD_writeG_local", &TCPConnection.writeG_local },
    .{ "netQ_TCPConnectionD__closeG_local", &TCPConnection._closeG_local },
    .{ "netQ_TCPConnectionD__abortG_local", &TCPConnection._abortG_local },
    .{ "netQ_TCPConnectionD___cleanup__G_local", &TCPConnection.__cleanup__G_local },
    .{ "netQ_TCPConnectionD___resume__", &TCPConnection.__resume__ },
    .{ "netQ_TCPListenerD__initG_local", &TCPListener._initG_local },
    .{ "netQ_TCPListenerD_closeG_local", &TCPListener.closeG_local },
    .{ "netQ_TCPListenerD___cleanup__G_local", &TCPListener.__cleanup__G_local },
    .{ "netQ_TCPListenerD___resume__", &TCPListener.__resume__ },
    .{ "netQ_TCPListenConnectionD__initG_local", &TCPListenConnection._initG_local },
    .{ "netQ_TCPListenConnectionD__read_startG_local", &TCPListenConnection._read_startG_local },
    .{ "netQ_TCPListenConnectionD_writeG_local", &TCPListenConnection.writeG_local },
    .{ "netQ_TCPListenConnectionD_closeG_local", &TCPListenConnection.closeG_local },
    .{ "netQ_TCPListenConnectionD_abortG_local", &TCPListenConnection.abortG_local },
    .{ "netQ_TCPListenConnectionD___cleanup__G_local", &TCPListenConnection.__cleanup__G_local },
    .{ "netQ_TCPListenConnectionD___resume__", &TCPListenConnection.__resume__ },
    .{ "netQ_TLSListenerD__initG_local", &TLSListener._initG_local },
    .{ "netQ_TLSListenerD_closeG_local", &TLSListener.closeG_local },
    .{ "netQ_TLSListenerD___cleanup__G_local", &TLSListener.__cleanup__G_local },
    .{ "netQ_TLSListenerD___resume__", &TLSListener.__resume__ },
    .{ "netQ_TLSListenConnectionD__initG_local", &TLSListenConnection._initG_local },
    .{ "netQ_TLSListenConnectionD__read_startG_local", &TLSListenConnection._read_startG_local },
    .{ "netQ_TLSListenConnectionD_writeG_local", &TLSListenConnection.writeG_local },
    .{ "netQ_TLSListenConnectionD_closeG_local", &TLSListenConnection.closeG_local },
    .{ "netQ_TLSListenConnectionD___cleanup__G_local", &TLSListenConnection.__cleanup__G_local },
    .{ "netQ_TLSListenConnectionD___resume__", &TLSListenConnection.__resume__ },
    .{ "netQ_TLSConnectionD__pin_affinityG_local", &TLSConnection._pin_affinityG_local },
    .{ "netQ_TLSConnectionD__connect_tlsG_local", &TLSConnection._connect_tlsG_local },
    .{ "netQ_TLSConnectionD__start_readingG_local", &TLSConnection._start_readingG_local },
    .{ "netQ_TLSConnectionD__abandon_handshakeG_local", &TLSConnection._abandon_handshakeG_local },
    .{ "netQ_TLSConnectionD_writeG_local", &TLSConnection.writeG_local },
    .{ "netQ_TLSConnectionD__closeG_local", &TLSConnection._closeG_local },
    .{ "netQ_TLSConnectionD___cleanup__G_local", &TLSConnection.__cleanup__G_local },
    .{ "netQ_TLSConnectionD___resume__", &TLSConnection.__resume__ },
};

comptime {
    common.exportAll(@This());
}
